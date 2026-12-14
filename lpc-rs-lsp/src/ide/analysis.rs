//! Keep just the resolved paths for the current diagnostic generation.
use std::{
    collections::HashMap,
    path::{Path, PathBuf},
};

use async_trait::async_trait;
use lpc_rs::compiler::{
    ast::{
        call_node::{CallChain, CallNode},
        expression_node::ExpressionNode,
        program_node::ProgramNode,
    },
    codegen::tree_walker::{TreeWalker, walk_call_root},
    compilation_context::CompilationContext,
};
use lpc_rs_errors::{Result, span::Span};

pub type Analysis = HashMap<PathBuf, Resolution>;

#[derive(Default)]
pub struct Resolution {
    pub inherits: HashMap<usize, PathBuf>,
    pub receivers: HashMap<usize, (String, PathBuf)>,
}

struct Collector<'a> {
    context: &'a CompilationContext,
    result: Resolution,
}

impl Collector<'_> {
    fn source_offset(&self, span: Span) -> Option<usize> {
        let map = self.context.diagnostic_sources.read();
        let source = map.get(span.file_id()).ok()?;
        (source.name() == self.context.source.name().as_str()).then_some(span.r())
    }

    fn path(&self, raw: &str, cwd: &Path) -> Option<PathBuf> {
        let paths = self.context.config.paths();
        let file = paths.in_game(raw, cwd);
        paths.confine(&file).ok()?;
        Some(paths.source(&file.source_file()).server().to_owned())
    }
}

#[async_trait]
impl TreeWalker for Collector<'_> {
    async fn visit_call_root(&mut self, node: &mut CallNode) -> Result<()> {
        if let CallChain::Root {
            receiver: Some(receiver),
            name,
            ..
        } = &node.chain
            && let ExpressionNode::String(literal) = receiver.as_ref()
            && let Some(end) = node.span.and_then(|span| self.source_offset(span))
            && let Some(path) = self.path(&literal.value, Path::new("/"))
        {
            self.result.receivers.insert(end, (name.to_string(), path));
        }
        walk_call_root(self, node).await
    }
}

pub async fn collect(program: &mut ProgramNode, context: &CompilationContext) -> Resolution {
    let mut collector = Collector {
        context,
        result: Resolution::default(),
    };
    for inherit in &program.inherits {
        if let Some(end) = inherit.span.and_then(|span| collector.source_offset(span))
            && let Some(path) = collector.path(&inherit.path, context.source.inheritance_cwd())
        {
            collector.result.inherits.insert(end, path);
        }
    }
    let _ = collector.visit_program(program).await;
    collector.result
}
