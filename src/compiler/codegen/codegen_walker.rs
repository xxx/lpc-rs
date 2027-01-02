use lpc_rs_core::null_mode::NullMode;
use std::{
    collections::{HashMap, VecDeque},
    sync::Arc,
};

use async_trait::async_trait;
use bit_set::BitSet;
use indexmap::IndexMap;
use lpc_rs_asm::{
    address::{Address, Label},
    instruction::{Arg, ArgList, Comparison, Instruction, ReverseRange},
};
use lpc_rs_core::{
    CREATE_FUNCTION, INIT_GLOBALS, INIT_PROGRAM, LpcIntInner, RegisterSize, ScopeId,
    call_namespace::CallNamespace,
    function_flags::FunctionFlags,
    function_receiver::FunctionReceiver,
    lpc_type::LpcType,
    mangle::Mangle,
    register::{Register, RegisterVariant},
    register_counter::RegisterCounter,
};
use lpc_rs_errors::{LpcError, Result, lpc_bug, lpc_error, lpc_warning, span::Span};
use lpc_rs_function_support::{
    constant::LpcConstant,
    function_prototype::{FunctionKind, FunctionPrototypeBuilder},
    program_function::ProgramFunction,
    symbol::Symbol,
};
use lpc_rs_utils::{lpc_string::LpcString, string::closure_arg_number};
use tracing::{instrument, trace};
use tree_walker::{Pass, TreeWalker};
use ustr::{Ustr, ustr};

use crate::{
    compiler::{
        ast::{
            array_node::ArrayNode,
            assignment_node::AssignmentNode,
            ast_node::{AstNode, AstNodeTrait, SpannedNode},
            binary_op_node::{BinaryOpNode, BinaryOperation},
            break_node::BreakNode,
            call_node::{CallChain, CallNode},
            cast_node::CastNode,
            catch_node::CatchNode,
            class_expression::{ClassInitNode, CompoundAssignmentNode, MemberNode},
            closure_node::ClosureNode,
            continue_node::ContinueNode,
            decl_node::DeclNode,
            do_while_node::DoWhileNode,
            expression_node::ExpressionNode,
            float_node::FloatNode,
            for_each_node::{FOREACH_INDEX, FOREACH_LENGTH, ForEachInit, ForEachNode},
            for_node::ForNode,
            function_def_node::{ARGV, FunctionDefNode},
            function_ptr_node::{FunctionPtrNode, FunctionPtrReceiver},
            if_node::IfNode,
            int_node::IntNode,
            label_node::LabelNode,
            mapping_node::MappingNode,
            operator_node::OperatorNode,
            program_node::ProgramNode,
            range_node::RangeNode,
            ref_node::RefNode,
            return_node::ReturnNode,
            string_node::StringNode,
            switch_node::SwitchNode,
            ternary_node::TernaryNode,
            unary_op_node::{UnaryOpNode, UnaryOperation},
            var_init_node::VarInitNode,
            var_node::VarNode,
            while_node::WhileNode,
        },
        callee::Callee,
        codegen::{tree_walker, tree_walker::ContextHolder},
        compilation_context::CompilationContext,
        diagnostics::Diagnostics,
        semantic::semantic_checks::node_type,
    },
    interpreter::{
        efun::{CALL_OTHER, CATCH, EFUN_PROTOTYPES, SIZEOF},
        program::{FunctionScope, GlobalVariable, Program, Region, dispatch_table},
    },
};

macro_rules! push_instruction {
    ($slf:expr, $inst:expr, $span:expr) => {
        $slf.function_stack
            .last_mut()
            .unwrap()
            .push_instruction($inst, $span);
    };
}

/// Where `break` and `continue` jump inside the innermost loop or `switch`.
#[derive(Debug)]
struct JumpTarget {
    pub break_target: Label,
    /// `None` inside a `switch` that no loop encloses.
    pub continue_target: Option<(Label, usize)>,
    pub break_catch_depth: usize,
}

impl JumpTarget {
    fn new(break_target: Label, continue_target: Label, catch_depth: usize) -> Self {
        Self {
            break_target,
            continue_target: Some((continue_target, catch_depth)),
            break_catch_depth: catch_depth,
        }
    }
}

/// Whether a loop condition holds without a test: absent, or a non-zero
/// integer literal.
fn always_true(condition: Option<&ExpressionNode>) -> bool {
    match condition {
        None => true,
        Some(ExpressionNode::Int(IntNode { value, .. })) => *value != 0,
        Some(_) => false,
    }
}

/// The comparison `op` makes, for the six that make one.
fn comparison_of(op: BinaryOperation) -> Option<Comparison> {
    Some(match op {
        BinaryOperation::Lt => Comparison::Lt,
        BinaryOperation::Lte => Comparison::Lte,
        BinaryOperation::Gt => Comparison::Gt,
        BinaryOperation::Gte => Comparison::Gte,
        BinaryOperation::EqEq => Comparison::Eq,
        BinaryOperation::NotEq => Comparison::Ne,
        _ => return None,
    })
}

/// A comparison's kind and operands, for a node that is one.
fn as_comparison(
    node: &mut ExpressionNode,
) -> Option<(Comparison, &mut ExpressionNode, &mut ExpressionNode)> {
    match node {
        ExpressionNode::BinaryOp(BinaryOpNode { op, l, r, .. }) => {
            comparison_of(*op).map(|kind| (kind, &mut **l, &mut **r))
        }
        _ => None,
    }
}

/// How the pool tells literals apart: floats by their bits, so `0.0` and
/// `-0.0` are two entries.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
enum ConstantKey {
    Nil,
    Int(LpcIntInner),
    Float(u64),
    String(Ustr),
}

impl From<&LpcConstant> for ConstantKey {
    fn from(constant: &LpcConstant) -> Self {
        match constant {
            LpcConstant::Nil => Self::Nil,
            LpcConstant::Int(x) => Self::Int(*x),
            LpcConstant::Float(x) => Self::Float(x.into_inner().to_bits()),
            LpcConstant::String(x) => Self::String(ustr(x.to_str())),
        }
    }
}

/// Which truth value of a condition takes the jump.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum JumpWhen {
    True,
    False,
}

impl JumpWhen {
    fn flipped(self) -> Self {
        match self {
            Self::True => Self::False,
            Self::False => Self::True,
        }
    }
}

/// The value register of `arg`, for a position semantic checks already
/// guarantee never receives a `ref` (`sizeof`'s argument, `call_other`'s
/// receiver and name).
fn expect_value(arg: Arg, span: Option<Span>) -> Result<RegisterVariant> {
    match arg {
        Arg::Value(r) => Ok(r),
        Arg::Ref(_) => Err(lpc_bug!(
            span,
            "a `ref` argument reached a value-only position"
        )),
        Arg::Spread(_) => Err(lpc_bug!(
            span,
            "a spread argument reached a value-only position"
        )),
    }
}

#[cold]
#[inline(never)]
fn register_limit_error(span: Option<Span>) -> LpcError {
    lpc_error!(
        span,
        "register allocation limit of {} exceeded",
        RegisterSize::MAX
    )
}

#[inline]
fn allocate_register(counter: &mut RegisterCounter, span: Option<Span>) -> Result<Register> {
    counter.next().ok_or_else(|| register_limit_error(span))
}

/// A tree walker that generates assembly language instructions based on an AST.
#[derive(Debug)]
pub struct CodegenWalker {
    /// Keep track of the current function being generated (including global
    /// initialization)
    function_stack: Vec<ProgramFunction>,

    /// Stack of HashMaps, with keys being Labels, and values being a set of indices of
    /// [`Instruction`]s that need to be patched once the labels have known [`Address`]es.
    backpatch_maps: Vec<HashMap<Label, BitSet>>,

    /// The pool index of each literal an open function has interned so
    /// far, one map per function on the stack, created on first use.
    constant_keys: Vec<HashMap<ConstantKey, RegisterSize>>,

    /// Counter for labels, as they need to be unique.
    label_count: usize,

    /// Function table. The keys are the mangled names of the functions.
    pub functions: HashMap<String, Arc<ProgramFunction>>,

    /// The initialization function for the program, which sets up global variables.
    initializer: Option<Arc<ProgramFunction>>,

    /// The mangled name of this program's own global initializer.
    init_globals: Ustr,

    /// Track where the result of a child branch is
    current_result: RegisterVariant,

    /// Internal counter to track which registers are used.
    register_counter: RegisterCounter,

    /// Counter for tracking globals
    global_counter: RegisterCounter,

    /// Compilation context
    context: CompilationContext,

    /// Labels where jumps at any particular time need to go to.
    jump_targets: Vec<JumpTarget>,

    /// Active catch handlers in the function being emitted.
    catch_depth: usize,

    /// The labels of each open `switch`'s cases in visit order, taken by
    /// `visit_label` as the bodies are emitted.
    case_labels: Vec<VecDeque<Label>>,

    /// Because Ranges have two results, we store both locations when we `visit_range`.
    visit_range_results: Option<(Option<RegisterVariant>, Option<RegisterVariant>)>,

    /// Track the final locations of closure arguments, so that deeply nested
    /// `$1`-type variables can resolve to the correct location.
    closure_arg_locations: Vec<Vec<RegisterVariant>>,
}

impl CodegenWalker {
    /// Create a new [`CodegenWalker`] that consumes the passed scopes
    ///
    /// # Arguments
    /// `context` - The [`CompilationContext`] state that this tree walker will
    /// use for its internal workings.
    pub fn new(context: CompilationContext) -> Self {
        let num_globals = context.num_globals;

        let mut result = Self {
            context,
            ..Self::default()
        };

        result.global_counter.set(num_globals);

        result.setup_init();

        result
    }

    /// Start this program's own global initializer, for the globals declared
    /// here; `init-program` runs the inherited blocks' initializers itself.
    #[instrument(skip_all)]
    pub fn setup_init(&mut self) {
        let prototype = FunctionPrototypeBuilder::default()
            .name(INIT_GLOBALS)
            .filename(self.context.source.input().clone())
            .return_type(LpcType::Void)
            .flags(FunctionFlags::from(&["private"][..]))
            .build()
            .expect("Failed to build init prototype");

        self.init_globals = ustr(&prototype.mangle());
        self.function_stack.push(ProgramFunction::new(prototype, 0));
    }

    /// The function that initializes a new object: each inherited block's
    /// globals in layout order, this program's own, then `create()` if any
    /// program in the chain defines it.
    fn build_initializer(&mut self, init_globals: Ustr) -> Result<ProgramFunction> {
        let prototype = FunctionPrototypeBuilder::default()
            .name(INIT_PROGRAM)
            .filename(self.context.source.input().clone())
            .return_type(LpcType::Void)
            .flags(FunctionFlags::default().with_ellipsis(true))
            .build()
            .expect("Failed to build initializer prototype");

        self.function_stack.push(ProgramFunction::new(prototype, 0));
        self.backpatch_maps.push(HashMap::new());
        self.register_counter.push();

        let inits: Vec<Ustr> = self.context.layout.iter().map(|r| r.init).collect();
        for init in inits.into_iter().chain(std::iter::once(init_globals)) {
            let list = self.arg_list(vec![], None)?;
            push_instruction!(self, Instruction::Call(init, list), None);
        }

        let mut populate_argv_index = None;
        if let Some((create, takes_args)) = self
            .context
            .lookup_function(CREATE_FUNCTION, &CallNamespace::Local)
            .map(|prototype| {
                (
                    ustr(&prototype.mangle()),
                    prototype.arity.num_args > 0 || prototype.flags.ellipsis(),
                )
            })
        {
            let args = if takes_args {
                let args = allocate_register(&mut self.register_counter, None)?.as_local();
                populate_argv_index = Some(self.current_address());
                push_instruction!(self, Instruction::PopulateArgv(args, 0, 0), None);
                vec![Arg::Spread(args)]
            } else {
                vec![]
            };
            let list = self.arg_list(args, None)?;
            push_instruction!(self, Instruction::Call(create, list), None);
        }

        // The initializer's value is `create()`'s, still in register 0.
        push_instruction!(self, Instruction::Ret, None);

        let func = self.finalize_function(populate_argv_index, None)?;
        self.register_counter.pop();

        Ok(func)
    }

    /// Consume this walker and convert it into a [`Program`]
    pub fn into_program(mut self) -> Result<Program> {
        use crate::interpreter::program::code_pool::GlobalRegion;
        use crate::interpreter::program::{Function, linker::ProgramLinker};

        self.ensure_sync()?;
        let num_globals = self.global_counter.number_emitted();
        let filename = self.context.source.program_path().clone();
        let layout: Box<[Region]> = std::mem::take(&mut self.context.layout)
            .into_iter()
            .chain(std::iter::once(Region {
                filename: filename.clone(),
                base: self.context.num_globals,
                count: num_globals - self.context.num_globals,
                init: self.init_globals,
            }))
            .collect();
        let defining_layout: Arc<[GlobalRegion]> = layout
            .iter()
            .map(|r| GlobalRegion {
                filename: r.filename.clone(),
                base: r.base,
                count: r.count,
            })
            .collect();
        let publish = |code: Arc<ProgramFunction>| -> Result<Function> {
            let code = Arc::unwrap_or_clone(code);
            Ok(Function::new(
                self.context
                    .code_pool
                    .publish(code, defining_layout.clone())?,
                0,
                num_globals,
            ))
        };

        let inherits = std::mem::take(&mut self.context.inherits);
        let direct_inherits = inherits.iter().map(|p| p.filename.clone()).collect();
        let mut parent_scopes = Vec::with_capacity(inherits.len());
        let mut inherited_function_scopes = HashMap::new();
        let mut linker = ProgramLinker::new(num_globals);
        let mut functions: IndexMap<ustr::Ustr, Function, ahash::RandomState> = IndexMap::default();
        let mut frozen_dispatch = HashMap::new();
        let mut global_variable_info = Vec::new();
        let mut global_variables: HashMap<String, Symbol> = HashMap::new();
        for parent in inherits {
            inherited_function_scopes.extend(
                parent
                    .inherited_function_scopes
                    .iter()
                    .map(|(path, scope)| (path.clone(), scope.clone())),
            );
            let scope = self.context.code_pool.parent_scope(&parent);
            inherited_function_scopes.insert(parent.filename.clone(), scope.clone());
            parent_scopes.push(scope);
            functions.extend(parent.functions(&mut linker)?);
            for (&name, function) in parent.functions.iter() {
                if function.private() || function.hidden() {
                    if let Some(target) = parent.target(name) {
                        frozen_dispatch.insert(name, ustr(&target.function.mangle()));
                    }
                } else {
                    frozen_dispatch.remove(&name);
                }
            }
            global_variable_info.extend(parent.global_variable_info.into_vec());
            for (name, mut symbol) in *parent.global_variables {
                symbol
                    .flags
                    .set_visibility(symbol.flags.visibility().restricted_by(parent.visibility));
                if symbol.visible_to_children()
                    || !global_variables
                        .get(&name)
                        .is_some_and(Symbol::visible_to_children)
                {
                    global_variables.insert(name, symbol);
                }
            }
        }
        for (name, code) in self.functions {
            functions.insert(ustr(&name), publish(code)?);
        }
        functions.shrink_to_fit();
        let initializer = self.initializer.map(publish).transpose()?;

        self.context.scopes.goto_root();
        let own_symbols = std::mem::take(&mut self.context.scopes.current_mut().unwrap().symbols);
        for symbol in own_symbols.values() {
            if let Some(RegisterVariant::Global(register)) = symbol.location {
                global_variable_info.push(GlobalVariable {
                    name: symbol.name.clone(),
                    filename: filename.clone(),
                    type_: symbol.type_,
                    flags: symbol.flags,
                    slot: register.index(),
                });
            }
        }
        global_variable_info.sort_unstable_by_key(|variable| variable.slot);
        global_variable_info.dedup_by_key(|variable| variable.slot);
        global_variables.extend(own_symbols);

        let mut unmangled_functions = functions
            .values()
            .filter(|f| !f.is_closure())
            .map(|f| (f.prototype.name.to_string(), f.clone()))
            .collect::<IndexMap<_, _, ahash::RandomState>>();
        unmangled_functions.shrink_to_fit();
        let dispatch = dispatch_table(&functions, &frozen_dispatch);
        let function_scope = Arc::new(FunctionScope::new(
            &filename,
            parent_scopes,
            std::mem::take(&mut self.context.inherit_names),
        ));
        Ok(Program {
            memory_size: Default::default(),
            filename,
            functions: Box::new(functions),
            dispatch: Box::new(dispatch),
            initializer,
            unmangled_functions: Box::new(unmangled_functions),
            function_scope,
            class_scope: self.context.class_scope.clone(),
            inherited_function_scopes: Box::new(inherited_function_scopes),
            global_variables: Box::new(global_variables),
            global_variable_info: global_variable_info.into_boxed_slice(),
            direct_inherits,
            num_globals,
            global_views: linker.finish(),
            layout,
            pragmas: self.context.pragmas,
            clones: Default::default(),
        })
    }

    fn type_index(
        &mut self,
        target: LpcType,
        span: Option<Span>,
    ) -> Result<lpc_rs_asm::instruction::TypeIndex> {
        let function = self
            .function_stack
            .last_mut()
            .ok_or_else(|| lpc_bug!(span, "type operand outside a function"))?;
        let index = if let Some(index) = function.types.iter().position(|type_| *type_ == target) {
            index
        } else {
            function.types.push(target);
            function.types.len() - 1
        };
        Ok(lpc_rs_asm::instruction::TypeIndex(u16::try_from(index)?))
    }

    fn guard_class(
        &mut self,
        location: RegisterVariant,
        target: LpcType,
        span: Option<Span>,
    ) -> Result<()> {
        if matches!(target, LpcType::Class(_, false)) {
            let index = self.type_index(target, span)?;
            push_instruction!(self, Instruction::Guard(location, index), span);
        }
        Ok(())
    }

    async fn member_target(&mut self, node: &mut MemberNode) -> Result<RegisterVariant> {
        node.receiver.visit(self).await?;
        let target = allocate_register(&mut self.register_counter, node.span)?.as_local();
        push_instruction!(
            self,
            Instruction::Copy(self.current_result, target),
            node.span
        );
        Ok(target)
    }

    fn ensure_sync(&self) -> Result<()> {
        for func in self
            .functions
            .values()
            .map(|f| f.as_ref())
            .chain(self.initializer.as_deref())
        {
            let a = func.instructions.len();
            let b = func.debug_spans.len();
            if a != b {
                return Err(LpcError::bug(format!(
                    concat!(
                        "Instructions (length {}) and `debug_spans` (length {}) for ",
                        "function `{}` are out of sync. This would be catastrophic at ",
                        "runtime, and indicates a major bug in the code generator."
                    ),
                    a,
                    b,
                    func.name()
                )));
            }
        }

        Ok(())
    }

    /// The main switch to determine which instruction we select for a binary
    /// operation
    fn choose_op_instruction(
        &self,
        op: BinaryOperation,
        reg_left: RegisterVariant,
        reg_right: RegisterVariant,
        reg_result: RegisterVariant,
    ) -> Instruction {
        match op {
            BinaryOperation::Add => Instruction::Add(reg_left, reg_right, reg_result),
            BinaryOperation::Sub => Instruction::Sub(reg_left, reg_right, reg_result),
            BinaryOperation::Mul => Instruction::Mul(reg_left, reg_right, reg_result),
            BinaryOperation::Div => Instruction::Div(reg_left, reg_right, reg_result),
            BinaryOperation::Mod => Instruction::Mod(reg_left, reg_right, reg_result),
            BinaryOperation::Index => Instruction::Load(reg_left, reg_right, reg_result),
            BinaryOperation::AndAnd => {
                unimplemented!("The short-circuiting behavior requires multiple instructions")
            }
            BinaryOperation::OrOr => {
                unimplemented!("The short-circuiting behavior requires multiple instructions")
            }
            BinaryOperation::And => Instruction::And(reg_left, reg_right, reg_result),
            BinaryOperation::Or => Instruction::Or(reg_left, reg_right, reg_result),
            BinaryOperation::Xor => Instruction::Xor(reg_left, reg_right, reg_result),
            BinaryOperation::EqEq => {
                Instruction::Cmp(Comparison::Eq, reg_left, reg_right, reg_result)
            }
            BinaryOperation::NotEq => {
                Instruction::Cmp(Comparison::Ne, reg_left, reg_right, reg_result)
            }
            BinaryOperation::Lt => {
                Instruction::Cmp(Comparison::Lt, reg_left, reg_right, reg_result)
            }
            BinaryOperation::Lte => {
                Instruction::Cmp(Comparison::Lte, reg_left, reg_right, reg_result)
            }
            BinaryOperation::Gt => {
                Instruction::Cmp(Comparison::Gt, reg_left, reg_right, reg_result)
            }
            BinaryOperation::Gte => {
                Instruction::Cmp(Comparison::Gte, reg_left, reg_right, reg_result)
            }
            BinaryOperation::Shl => Instruction::Shl(reg_left, reg_right, reg_result),
            BinaryOperation::Shr => Instruction::Shr(reg_left, reg_right, reg_result),
            BinaryOperation::Compose => unimplemented!(
                "Composition takes multiple instructions, so this is done elsewhere."
            ),
        }
    }

    /// A special case for function def parameters, where we don't want to
    /// generate code for default arguments - we just want to have it on
    /// hand to refer to when we generate code for calls.
    async fn visit_parameter(&mut self, node: &VarInitNode) -> Result<RegisterVariant> {
        let loc = self.assign_sym_location(&node.name)?;

        if let Some(sym) = self.context.lookup_var(node.name) {
            let func = self.function_stack.last_mut().unwrap();
            func.local_variables.push(sym.clone())
        }

        Ok(loc)
    }

    /// The location a read of `name` resolves to — a variable read inside its
    /// own initializer is given one here.
    fn location_of(&mut self, name: &str) -> Result<RegisterVariant> {
        match self.context.lookup_var(name).and_then(|sym| sym.location) {
            Some(loc) => Ok(loc),
            None => self.assign_sym_location(name),
        }
    }

    /// The location of `name` in the current scope: a captured symbol keeps
    /// the cell the scope walker laid out, any other takes the next free register.
    /// Whether the code being emitted sits inside a loop body, through any
    /// `switch`.
    fn inside_a_loop(&self) -> bool {
        self.jump_targets
            .iter()
            .any(|target| target.continue_target.is_some())
    }

    fn assign_sym_location(&mut self, name: &str) -> Result<RegisterVariant> {
        let Some(sym) = self.context.lookup_var_mut(name) else {
            return Ok(RegisterVariant::Local(Register(0)));
        };

        if sym.upvalue {
            return sym
                .location
                .ok_or_else(|| lpc_bug!("captured `{}` was never given a cell", name));
        }

        let current_register = if sym.is_global() {
            allocate_register(&mut self.global_counter, sym.span)?.as_global()
        } else {
            allocate_register(&mut self.register_counter, sym.span)?.as_local()
        };

        trace!("Assigning location {} to {}", current_register, sym);

        sym.location = Some(current_register);

        Ok(current_register)
    }

    async fn emit_index_bound(
        &mut self,
        expr: &mut ExpressionNode,
    ) -> Result<(RegisterVariant, bool)> {
        let (expr, from_end) = match expr {
            ExpressionNode::UnaryOp(UnaryOpNode {
                op: UnaryOperation::FromEnd,
                expr,
                ..
            }) => (&mut **expr, true),
            expr => (expr, false),
        };
        expr.visit(self).await?;
        Ok((self.current_result, from_end))
    }

    async fn emit_index(
        &mut self,
        container: RegisterVariant,
        expr: &mut ExpressionNode,
    ) -> Result<RegisterVariant> {
        let (index, from_end) = self.emit_index_bound(expr).await?;
        if from_end {
            let result = allocate_register(&mut self.register_counter, expr.span())?.as_local();
            push_instruction!(
                self,
                Instruction::IndexFromEnd(container, index, result),
                expr.span()
            );
            Ok(result)
        } else {
            Ok(index)
        }
    }

    async fn emit_compound_index_assignment(
        &mut self,
        lhs: &mut ExpressionNode,
        rhs: &mut ExpressionNode,
        op: BinaryOperation,
        span: Option<Span>,
    ) -> Result<()> {
        let target = node_type(lhs, &self.context)?;
        let ExpressionNode::BinaryOp(BinaryOpNode {
            op: BinaryOperation::Index,
            l: container,
            r: index,
            ..
        }) = lhs
        else {
            return Err(lpc_bug!(span, "compound target must be indexed"));
        };
        container.visit(self).await?;
        let saved_container = allocate_register(&mut self.register_counter, span)?.as_local();
        push_instruction!(
            self,
            Instruction::Copy(self.current_result, saved_container),
            span
        );
        let index = self.emit_index(saved_container, index).await?;
        let saved_index = allocate_register(&mut self.register_counter, span)?.as_local();
        push_instruction!(self, Instruction::Copy(index, saved_index), span);
        let old = allocate_register(&mut self.register_counter, span)?.as_local();
        push_instruction!(
            self,
            Instruction::Load(saved_container, saved_index, old),
            span
        );
        self.guard_class(old, target, span)?;
        let result = allocate_register(&mut self.register_counter, span)?.as_local();
        let short = matches!(op, BinaryOperation::AndAnd | BinaryOperation::OrOr);
        let end = self.new_label("indexed-assignment-end");
        if short {
            let initial = if op == BinaryOperation::AndAnd {
                self.constant(LpcConstant::Int(0), span)?
            } else {
                old
            };
            push_instruction!(self, Instruction::Copy(initial, result), span);
            self.schedule_backpatch(&end, self.current_address())?;
            let jump = if op == BinaryOperation::AndAnd {
                Instruction::Jz(old, Address(0))
            } else {
                Instruction::Jnz(old, Address(0))
            };
            push_instruction!(self, jump, span);
        }
        rhs.visit(self).await?;
        if short {
            push_instruction!(self, Instruction::Copy(self.current_result, result), span);
            self.insert_label(end, self.current_address());
        } else {
            let instruction = self.choose_op_instruction(op, old, self.current_result, result);
            push_instruction!(self, instruction, span);
        }
        self.guard_class(result, target, span)?;
        push_instruction!(
            self,
            Instruction::Store(result, saved_container, saved_index),
            span
        );
        self.current_result = result;
        Ok(())
    }

    fn expression_may_mutate(expr: &ExpressionNode) -> bool {
        match expr {
            ExpressionNode::Int(_)
            | ExpressionNode::Float(_)
            | ExpressionNode::String(_)
            | ExpressionNode::Nil(_)
            | ExpressionNode::Var(_)
            | ExpressionNode::Ref(_) => false,
            ExpressionNode::UnaryOp(node) => {
                matches!(node.op, UnaryOperation::Inc | UnaryOperation::Dec)
                    || Self::expression_may_mutate(&node.expr)
            }
            ExpressionNode::BinaryOp(node) => {
                Self::expression_may_mutate(&node.l) || Self::expression_may_mutate(&node.r)
            }
            ExpressionNode::Cast(node) => Self::expression_may_mutate(&node.expr),
            ExpressionNode::Spread(node) => Self::expression_may_mutate(&node.expr),
            ExpressionNode::Array(node) => node.value.iter().any(Self::expression_may_mutate),
            ExpressionNode::FunctionPtr(node) => {
                node.arguments
                    .iter()
                    .flatten()
                    .flatten()
                    .any(Self::expression_may_mutate)
                    || matches!(
                        &node.receiver,
                        Some(FunctionPtrReceiver::Static(receiver)) if Self::expression_may_mutate(receiver)
                    )
            }
            _ => true,
        }
    }

    /// Emit the instruction(s) to take the range of an array, string or bytes
    /// # Arguments
    /// `reference` - The [`Register`] holding the reference to the ref we're
    /// taking a slice from. `node` - A reference to the [`RangeNode`] that
    /// holds the range of the slice we're taking.
    async fn emit_range(&mut self, reference: RegisterVariant, node: &mut RangeNode) -> Result<()> {
        let start_may_mutate = node
            .l
            .as_ref()
            .as_ref()
            .is_some_and(Self::expression_may_mutate);
        let end_may_mutate = node
            .r
            .as_ref()
            .as_ref()
            .is_some_and(Self::expression_may_mutate);
        let reference = if (start_may_mutate || end_may_mutate)
            && !matches!(reference, RegisterVariant::Constant(_))
        {
            self.current_result = reference;
            self.save_result(node.span)?
        } else {
            reference
        };
        let (first_index, start_from_end) = if let Some(expr) = &mut *node.l {
            let (value, from_end) = self.emit_index_bound(expr).await?;
            let value = if end_may_mutate && !matches!(value, RegisterVariant::Constant(_)) {
                self.save_result(expr.span())?
            } else {
                value
            };
            (value, from_end)
        } else {
            // Default to 0. No instruction needed as the value in registers defaults to int
            // 0.
            (
                allocate_register(&mut self.register_counter, node.span)?.as_local(),
                false,
            )
        };

        let (second_index, end_from_end) = if let Some(expr) = &mut *node.r {
            self.emit_index_bound(expr).await?
        } else {
            // A missing range end means just go to the end of the array.
            (self.constant(LpcConstant::Int(-1), node.span)?, false)
        };

        let result = allocate_register(&mut self.register_counter, node.span)?.as_local();
        self.current_result = result;
        let direction = match (start_from_end, end_from_end) {
            (true, true) => Some(ReverseRange::Both),
            (true, false) => Some(ReverseRange::Start),
            (false, true) => Some(ReverseRange::End),
            (false, false) => None,
        };
        let instruction = match direction {
            Some(kind) => {
                Instruction::RangeFromEnd(kind, reference, first_index, second_index, result)
            }
            None => Instruction::Range(reference, first_index, second_index, result),
        };
        push_instruction!(self, instruction, node.span);

        Ok(())
    }

    fn save_result(&mut self, span: Option<Span>) -> Result<RegisterVariant> {
        let saved = allocate_register(&mut self.register_counter, span)?.as_local();
        push_instruction!(self, Instruction::Copy(self.current_result, saved), span);
        Ok(saved)
    }

    fn capture_result(
        &mut self,
        mutates_later: bool,
        span: Option<Span>,
    ) -> Result<RegisterVariant> {
        if mutates_later && !matches!(self.current_result, RegisterVariant::Constant(_)) {
            self.save_result(span)
        } else {
            Ok(self.current_result)
        }
    }

    async fn capture_assignment_owner(
        &mut self,
        owner: &mut ExpressionNode,
        span: Option<Span>,
    ) -> Result<(RegisterVariant, Instruction)> {
        let value = allocate_register(&mut self.register_counter, span)?.as_local();
        let writeback = match owner {
            ExpressionNode::Var(_) => {
                owner.visit(self).await?;
                let location = self.current_result;
                push_instruction!(self, Instruction::Copy(location, value), span);
                Instruction::Copy(value, location)
            }
            ExpressionNode::Member(member) => {
                let receiver = self.member_target(member).await?;
                push_instruction!(
                    self,
                    Instruction::MemberLoad(receiver, member.name, value),
                    span
                );
                Instruction::MemberStore(value, receiver, member.name)
            }
            ExpressionNode::BinaryOp(BinaryOpNode {
                op: BinaryOperation::Index,
                l,
                r,
                ..
            }) => {
                l.visit(self).await?;
                let container = self.save_result(l.span())?;
                self.current_result = self.emit_index(container, r).await?;
                let key = self.save_result(r.span())?;
                push_instruction!(self, Instruction::Load(container, key, value), span);
                Instruction::Store(value, container, key)
            }
            _ => return Err(lpc_bug!(span, "invalid assignment owner")),
        };
        Ok((value, writeback))
    }

    async fn emit_index_assignment(
        &mut self,
        owner: &mut ExpressionNode,
        index: &mut ExpressionNode,
        rhs: &mut ExpressionNode,
        span: Option<Span>,
    ) -> Result<()> {
        rhs.visit(self).await?;
        let (replacement, value, writeback) = if matches!(owner, ExpressionNode::Var(_))
            && matches!(index, ExpressionNode::Int(_) | ExpressionNode::Var(_))
        {
            // A literal or variable index cannot reassign the RHS or owner.
            let replacement = self.current_result;
            owner.visit(self).await?;
            (replacement, self.current_result, None)
        } else {
            let replacement = self.save_result(rhs.span())?;
            let (value, writeback) = self.capture_assignment_owner(owner, span).await?;
            (replacement, value, Some(writeback))
        };
        let index = self.emit_index(value, index).await?;
        let end = self.new_label("index-assignment-end");
        self.schedule_backpatch(&end, self.current_address())?;
        push_instruction!(
            self,
            Instruction::AssignIndex(replacement, value, index, Address(0)),
            span
        );
        if let Some(writeback) = writeback {
            push_instruction!(self, writeback, span);
        }
        self.insert_label(end, self.current_address());
        self.current_result = replacement;
        Ok(())
    }

    async fn emit_slice_assignment(
        &mut self,
        owner: &mut ExpressionNode,
        range: &mut RangeNode,
        rhs: &mut ExpressionNode,
        span: Option<Span>,
    ) -> Result<()> {
        rhs.visit(self).await?;
        let replacement = self.save_result(rhs.span())?;
        let (value, writeback) = self.capture_assignment_owner(owner, span).await?;
        let (start, start_from_end) = if let Some(expr) = &mut *range.l {
            let (value, reverse) = self.emit_index_bound(expr).await?;
            self.current_result = value;
            (self.save_result(expr.span())?, reverse)
        } else {
            (self.constant(LpcConstant::Int(0), span)?, false)
        };
        let (end, end_from_end) = if let Some(expr) = &mut *range.r {
            self.emit_index_bound(expr).await?
        } else {
            (self.constant(LpcConstant::Int(-1), span)?, false)
        };
        let direction = match (start_from_end, end_from_end) {
            (true, true) => Some(ReverseRange::Both),
            (true, false) => Some(ReverseRange::Start),
            (false, true) => Some(ReverseRange::End),
            (false, false) => None,
        };
        push_instruction!(
            self,
            Instruction::ReplaceRange(direction, value, start, end, replacement),
            span
        );
        push_instruction!(self, writeback, span);
        self.current_result = replacement;
        Ok(())
    }

    /// Emit a numbered label with prefix `T`, tracking the current count.
    fn new_label<T>(&mut self, prefix: T) -> String
    where
        T: AsRef<str>,
    {
        let r = format!("{}_{}", prefix.as_ref(), self.label_count);
        self.label_count += 1;
        r
    }

    /// Backpatch the instructions of the passed function, based on the map of
    /// labels and addresses.
    fn backpatch(
        backpatch_map: &HashMap<Label, BitSet>,
        function: &mut ProgramFunction,
    ) -> Result<()> {
        let Some(labels) = &function.labels else {
            return Err(lpc_bug!(
                "No labels found in function `{}`",
                function.name()
            ));
        };

        for (label, addresses) in backpatch_map {
            let Some(label_address) = labels.get(label) else {
                return Err(lpc_bug!(
                    "Label `{}` not found in function `{}`",
                    label,
                    function.name()
                ));
            };

            for address in addresses {
                let Some(instruction) = function.instructions.get_mut(address) else {
                    return Err(lpc_bug!(
                        "Instruction at address {} not found in function `{}`",
                        address,
                        function.name()
                    ));
                };
                instruction.backpatch(*label_address)?
            }
        }

        Ok(())
    }

    /// Append a backpatch entry to the current backpatch map.
    ///
    /// # Arguments
    /// `label` - The label, whose address we're going to insert back into the instructions.
    /// `instruction_address` - The address of the instruction that needs to be backpatched.
    ///
    /// # Errors
    /// If there is no backpatch map to append to, an error is returned.
    ///
    /// # Panics
    /// If the instruction address is already in the backpatch map for the given label.
    fn schedule_backpatch(&mut self, label: &Label, instruction_address: Address) -> Result<()> {
        let Some(backpatch_map) = self.backpatch_maps.last_mut() else {
            return Err(lpc_bug!("No backpatch map found to append to"));
        };

        if let Some(bitset) = backpatch_map.get_mut(label) {
            debug_assert!(
                !bitset.contains(instruction_address.0),
                "Backpatching the same instruction twice"
            );
            bitset.insert(instruction_address.0);
        } else {
            let mut bitset = BitSet::new();
            bitset.insert(instruction_address.0);
            backpatch_map.insert(label.to_string(), bitset);
        }

        Ok(())
    }

    async fn emit_catch<T: AstNodeTrait + Send>(
        &mut self,
        body: &mut T,
        span: Option<Span>,
    ) -> Result<()> {
        let result_register = allocate_register(&mut self.register_counter, span)?.as_local();
        let start_address = self.current_address();
        push_instruction!(
            self,
            Instruction::CatchStart(result_register, Address(0)),
            span
        );

        let enclosing_depth = self.catch_depth;
        self.catch_depth += 1;
        let result = body.visit(self).await;
        self.catch_depth = enclosing_depth;
        result?;

        // Error unwinding resumes at CatchEnd so it removes the handled catch too.
        let end_address = self.current_address();
        self.function_stack.last_mut().unwrap().instructions[start_address.0] =
            Instruction::CatchStart(result_register, end_address);
        push_instruction!(self, Instruction::CatchEnd, span);
        self.current_result = result_register;
        Ok(())
    }

    fn leave_catches(&mut self, target_depth: usize, span: Option<Span>) {
        for _ in target_depth..self.catch_depth {
            push_instruction!(self, Instruction::CatchEnd, span);
        }
    }

    /// The operand of `constant` in the current function's pool, interned
    /// on first use.
    fn constant(&mut self, constant: LpcConstant, span: Option<Span>) -> Result<RegisterVariant> {
        let key = ConstantKey::from(&constant);
        let depth = self.function_stack.len();
        let Some(function) = self.function_stack.last_mut() else {
            return Err(lpc_bug!(span, "no open function to intern a constant into"));
        };
        self.constant_keys.resize_with(depth, HashMap::new);
        let keys = self.constant_keys.last_mut().unwrap();
        if let Some(&index) = keys.get(&key) {
            return Ok(Register(index).as_constant());
        }

        let pool = &mut function.constants;
        let Ok(index) = RegisterSize::try_from(pool.len()) else {
            return Err(lpc_error!(
                span,
                "too many constants in one function (the limit is {})",
                usize::from(RegisterSize::MAX) + 1
            ));
        };
        pool.push(constant);
        keys.insert(key, index);
        Ok(Register(index).as_constant())
    }

    /// Replace the last callee's result with this function's default return value.
    fn default_result(&mut self, span: Option<Span>) -> Result<()> {
        let type_ = self.function_stack.last().unwrap().return_type();
        let value = LpcConstant::default_for(type_, self.context.config.null_mode);
        let zero = self.constant(value, span)?;
        push_instruction!(self, Instruction::Copy(zero, Register(0).as_local()), span);
        Ok(())
    }

    /// The operand naming `args` in the current function's argument lists,
    /// a fresh entry per call or spreading array literal.
    fn arg_list(&mut self, args: Vec<Arg>, span: Option<Span>) -> Result<ArgList> {
        let Some(function) = self.function_stack.last_mut() else {
            return Err(lpc_bug!(
                span,
                "no open function to add an argument list to"
            ));
        };
        let Ok(index) = u16::try_from(function.arg_lists.len()) else {
            return Err(lpc_error!(
                span,
                "too many calls or spreading array literals in one function (the limit is {})",
                usize::from(u16::MAX) + 1
            ));
        };
        function.arg_lists.push(args);
        Ok(ArgList(index))
    }

    /// The condition form of an expression: code that jumps to `label` when
    /// the expression's truth is `when` and falls through otherwise, leaving
    /// no value behind. `&&`, `||`, `!`, and integer literals become jumps
    /// alone; anything else is visited for its value and tested once.
    async fn emit_condition(
        &mut self,
        node: &mut ExpressionNode,
        when: JumpWhen,
        label: &Label,
    ) -> Result<()> {
        Box::pin(async move {
            let span = node.span();

            if let Some((kind, l, r)) = as_comparison(node) {
                l.visit(self).await?;
                let left = self.capture_result(Self::expression_may_mutate(r), l.span())?;
                r.visit(self).await?;
                let right = self.current_result;
                return self.emit_compare_jump(kind, left, right, when, label, span);
            }

            match node {
                ExpressionNode::Int(IntNode { value, .. }) => {
                    if (*value != 0) == (when == JumpWhen::True) {
                        self.schedule_backpatch(label, self.current_address())?;
                        push_instruction!(self, Instruction::Jmp(Address(0)), span);
                    }
                }
                ExpressionNode::UnaryOp(UnaryOpNode {
                    op: UnaryOperation::Bang,
                    expr,
                    ..
                }) => {
                    self.emit_condition(expr, when.flipped(), label).await?;
                }
                ExpressionNode::BinaryOp(BinaryOpNode {
                    op: op @ (BinaryOperation::AndAnd | BinaryOperation::OrOr),
                    l,
                    r,
                    ..
                }) => {
                    // The polarity a single operand can decide on its own.
                    let direct = if *op == BinaryOperation::AndAnd {
                        JumpWhen::False
                    } else {
                        JumpWhen::True
                    };

                    if when == direct {
                        self.emit_condition(l, when, label).await?;
                        self.emit_condition(r, when, label).await?;
                    } else {
                        let skip_label = self.new_label("condition-skip");
                        self.emit_condition(l, direct, &skip_label).await?;
                        self.emit_condition(r, when, label).await?;
                        self.insert_label(skip_label, self.current_address());
                    }
                }
                _ => {
                    node.visit(self).await?;
                    self.schedule_backpatch(label, self.current_address())?;
                    let instruction = match when {
                        JumpWhen::True => Instruction::Jnz(self.current_result, Address(0)),
                        JumpWhen::False => Instruction::Jz(self.current_result, Address(0)),
                    };
                    push_instruction!(self, instruction, span);
                }
            }

            Ok(())
        })
        .await
    }

    /// An unconditional jump to `label`, patched once the label is placed.
    fn emit_jump(&mut self, label: &Label, span: Option<Span>) -> Result<()> {
        self.schedule_backpatch(label, self.current_address())?;
        push_instruction!(self, Instruction::Jmp(Address(0)), span);
        Ok(())
    }

    /// A fused compare-and-branch to `label`, taken when `left kind right`
    /// holds and `when` is true, or does not hold and `when` is false.
    fn emit_compare_jump(
        &mut self,
        kind: Comparison,
        left: RegisterVariant,
        right: RegisterVariant,
        when: JumpWhen,
        label: &Label,
        span: Option<Span>,
    ) -> Result<()> {
        self.schedule_backpatch(label, self.current_address())?;
        let instruction = match when {
            JumpWhen::True => Instruction::Jcmp(kind, left, right, Address(0)),
            JumpWhen::False => Instruction::Jncmp(kind, left, right, Address(0)),
        };
        push_instruction!(self, instruction, span);
        Ok(())
    }

    /// Open an inverted loop: jump forward to its test, unless the condition
    /// always holds and the bottom test will be a bare jump back.
    fn emit_loop_entry(
        &mut self,
        condition: Option<&ExpressionNode>,
        test_label: &Label,
        span: Option<Span>,
    ) -> Result<()> {
        if always_true(condition) {
            return Ok(());
        }

        self.emit_jump(test_label, span)
    }

    /// Close an inverted loop: jump back to `start_label` while the condition
    /// holds.
    async fn emit_loop_test(
        &mut self,
        condition: Option<&mut ExpressionNode>,
        start_label: &Label,
        span: Option<Span>,
    ) -> Result<()> {
        match condition {
            Some(condition) => {
                self.emit_condition(condition, JumpWhen::True, start_label)
                    .await
            }
            None => self.emit_jump(start_label, span),
        }
    }

    /// The address the next pushed instruction takes.
    fn current_address(&self) -> Address {
        let a = match self.function_stack.last() {
            Some(x) => x.instructions.len(),
            None => 0,
        };

        Address::from(a)
    }

    /// A trailing `Ret` can still be bypassed by a branch to the end of the body.
    fn needs_implicit_return(&mut self) -> Result<bool> {
        let func = self.function_stack.last_mut().unwrap();
        if func.instructions.last() != Some(&Instruction::Ret) {
            return Ok(true);
        }

        Self::backpatch(self.backpatch_maps.last().unwrap(), func)?;
        let mut visited = BitSet::with_capacity(func.instructions.len());
        let mut pending = vec![0];
        while let Some(at) = pending.pop() {
            if at == func.instructions.len() {
                return Ok(true);
            }
            if !visited.insert(at) {
                continue;
            }
            match func.instructions[at] {
                Instruction::Ret => {}
                Instruction::Jmp(address) => pending.push(address.0),
                Instruction::PopulateDefaults => {
                    // Default initializers are appended later and jump back to the body.
                    pending.push(at + 1 + usize::from(func.arity().num_default_args));
                }
                instruction => {
                    pending.push(at + 1);
                    if let Some(address) = instruction.address() {
                        pending.push(address.0);
                    }
                }
            }
        }
        Ok(false)
    }

    #[inline]
    fn insert_label<T>(&mut self, label: T, address: Address)
    where
        T: Into<String>,
    {
        self.function_stack
            .last_mut()
            .unwrap()
            .insert_label(label, address);
    }

    // Get a reference to the current [`CompilationContext`]
    pub fn context(&self) -> &CompilationContext {
        &self.context
    }

    pub fn context_mut(&mut self) -> &mut CompilationContext {
        &mut self.context
    }

    fn setup_populate_defaults(
        &mut self,
        span: Option<Span>,
        num_default_args: RegisterSize,
    ) -> Option<Address> {
        if num_default_args == 0 {
            return None;
        }

        let address = Some(self.current_address());

        let instruction = Instruction::PopulateDefaults;
        push_instruction!(self, instruction, span);

        // these addresses are backpatched later, once we have them.
        for _ in 0..num_default_args {
            let instruction = Instruction::Jmp(Address(0));
            push_instruction!(self, instruction, span);
        }

        address
    }

    fn setup_populate_argv(
        &mut self,
        ellipsis: bool,
        collector: Option<&VarInitNode>,
        span: Option<Span>,
        passed_param_count: RegisterSize,
    ) -> Result<Option<Address>> {
        if ellipsis {
            let name = collector.map_or(ARGV, |param| param.name.as_str());
            let argv_location = self.assign_sym_location(name)?;

            if let Some(sym) = self.context.lookup_var(name)
                && let Some(func) = self.function_stack.last_mut()
            {
                func.local_variables.push(sym.clone())
            }

            let result = Some(self.current_address());

            // The local count is backpatched after the function body is generated.
            let instruction = Instruction::PopulateArgv(argv_location, passed_param_count, 0);
            push_instruction!(self, instruction, span);

            Ok(result)
        } else {
            Ok(None)
        }
    }

    async fn init_default_params(
        &mut self,
        parameters: &mut [VarInitNode],
        declared_arg_locations: &[RegisterVariant],
        span: Option<Span>,
        populate_defaults_index: Address,
    ) -> Result<()> {
        let mut default_init_addresses = vec![];

        for (idx, parameter) in parameters.iter_mut().enumerate() {
            if let Some(value) = &mut parameter.value {
                default_init_addresses.push(self.current_address());

                // generate code for only the value, then copy by hand, because we
                // pre-generated locations of the parameters above.
                value.visit(self).await?;
                self.guard_class(
                    self.current_result,
                    parameter.type_.resolved()?,
                    parameter.span,
                )?;
                let instruction =
                    Instruction::Copy(self.current_result, declared_arg_locations[idx]);
                push_instruction!(self, instruction, span);
            }
        }

        // backpatch the the correct init addresses for the PopulateDefaults call.
        let sym = self.function_stack.last_mut().unwrap();
        let instruction = &sym.instructions[populate_defaults_index.0];
        if matches!(instruction, Instruction::PopulateDefaults) {
            let idx = populate_defaults_index.0;
            for i in 1..=default_init_addresses.len() {
                debug_assert!(
                    matches!(sym.instructions[idx + i], Instruction::Jmp(_)),
                    "Expected a Jmp instruction for argument default {}.",
                    i
                );
                sym.instructions[idx + i] = Instruction::Jmp(default_init_addresses[i - 1]);
            }
        } else {
            return Err(lpc_bug!(span, "Invalid populate_defaults_index"));
        }

        // jump back to the function now that defaults are populated.
        let instruction =
            Instruction::Jmp(populate_defaults_index + 1 + default_init_addresses.len());
        push_instruction!(self, instruction, span);

        Ok(())
    }

    /// Seal the function on top of the stack: backpatch its labels, run the
    /// peephole, pack its registers, then backpatch argv with the packed
    /// locals count.
    fn finalize_function(
        &mut self,
        populate_argv_index: Option<Address>,
        span: Option<Span>,
    ) -> Result<ProgramFunction> {
        let backpatch_map = self.backpatch_maps.pop().unwrap();
        let mut func = self.function_stack.pop().unwrap();
        func.null_mode = self.context.config.null_mode;
        func.class_scope = self.context.class_scope.clone();
        self.constant_keys.truncate(self.function_stack.len());
        Self::backpatch(&backpatch_map, &mut func)?;
        super::peephole::peephole(&mut func);
        super::register_packing::pack(&mut func);
        if let Some(idx) = populate_argv_index {
            Self::backpatch_populate_argv(&mut func, idx, span)?;
        }
        Ok(func)
    }

    fn backpatch_populate_argv(
        func: &mut ProgramFunction,
        populate_argv_address: Address,
        span: Option<Span>,
    ) -> Result<()> {
        let instruction = &func.instructions[populate_argv_address.0];

        if let Instruction::PopulateArgv(loc, num_args, _) = instruction {
            let new_instruction = Instruction::PopulateArgv(*loc, *num_args, func.num_locals);
            func.instructions[populate_argv_address.0] = new_instruction;

            Ok(())
        } else {
            Err(lpc_error!(span, "Invalid populate_argv_index"))
        }
    }

    async fn visit_parameters(&mut self, nodes: &[VarInitNode]) -> Result<Vec<RegisterVariant>> {
        let mut result = Vec::with_capacity(nodes.len());

        for node in nodes {
            result.push(self.visit_parameter(node).await?);
        }

        Ok(result)
    }

    /// Visit the present arguments of a partial application, in order;
    /// the register each landed in, `None` for a hole.
    async fn visit_partial_arguments(
        &mut self,
        arguments: &mut Option<Vec<Option<ExpressionNode>>>,
        mutates_after: bool,
    ) -> Result<Vec<Option<RegisterVariant>>> {
        let mut applied = vec![];
        if let Some(args) = arguments {
            let last_mutation = args
                .iter()
                .rposition(|argument| argument.as_ref().is_some_and(Self::expression_may_mutate));
            for (index, argument) in args.iter_mut().enumerate() {
                if let Some(n) = argument {
                    n.visit(self).await?;
                    let mutates_later =
                        mutates_after || last_mutation.is_some_and(|last| index < last);
                    applied.push(Some(self.capture_result(mutates_later, n.span())?));
                } else {
                    applied.push(None);
                }
            }
        }
        Ok(applied)
    }

    /// Stage every slot for the pointer constant that follows; only after
    /// every argument and the receiver ran, so a pointer made inside one
    /// of them consumes its own slots.
    fn stage_partial_arguments(&mut self, applied: &[Option<RegisterVariant>], span: Option<Span>) {
        for a in applied {
            let instruction = Instruction::PushPartialArg(*a);
            push_instruction!(self, instruction, span);
        }
    }

    /// `++`/`--` on `container[index]`: the element is loaded, stepped and
    /// stored back — `Inc` on the loaded copy left the container as it was.
    async fn step_element(
        &mut self,
        container: &mut ExpressionNode,
        index: &mut ExpressionNode,
        op: UnaryOperation,
        is_post: bool,
        span: Option<Span>,
    ) -> Result<()> {
        container.visit(self).await?;
        let container_result = self.current_result;
        let index_result = self.emit_index(container_result, index).await?;

        let element = allocate_register(&mut self.register_counter, span)?.as_local();
        let load = Instruction::Load(container_result, index_result, element);
        push_instruction!(self, load, span);

        let result = if is_post {
            let before = allocate_register(&mut self.register_counter, span)?.as_local();
            let copy = Instruction::Copy(element, before);
            push_instruction!(self, copy, span);
            before
        } else {
            element
        };

        let step = if op == UnaryOperation::Inc {
            Instruction::Inc(element)
        } else {
            Instruction::Dec(element)
        };
        push_instruction!(self, step, span);
        let store = Instruction::Store(element, container_result, index_result);
        push_instruction!(self, store, span);

        self.current_result = result;
        Ok(())
    }
}

impl ContextHolder for CodegenWalker {
    fn into_context(self) -> CompilationContext {
        self.context
    }
}

impl Pass for CodegenWalker {
    fn new(context: CompilationContext) -> Self {
        CodegenWalker::new(context)
    }

    fn diagnostics_mut(&mut self) -> &mut Diagnostics {
        &mut self.context.diagnostics
    }
}

#[async_trait]
impl TreeWalker for CodegenWalker {
    fn enter_scope(&mut self, scope_id: &mut Option<ScopeId>) {
        self.context.scopes.goto(*scope_id);
    }

    fn exit_scope(&mut self) {
        self.context.scopes.pop();
    }

    #[instrument(skip_all)]
    async fn visit_array(&mut self, node: &mut ArrayNode) -> Result<()> {
        if node
            .value
            .iter()
            .any(|item| matches!(item, ExpressionNode::Spread(_)))
        {
            let mut items = Vec::with_capacity(node.value.len());
            for item in &mut node.value {
                let (expression, spread) = match item {
                    ExpressionNode::Spread(node) => (&mut *node.expr, true),
                    expression => (expression, false),
                };
                expression.visit(self).await?;
                let mut value = self.current_result;
                if !matches!(value, RegisterVariant::Constant(_)) {
                    // Later expressions may reassign the register that supplied this value.
                    let saved = allocate_register(&mut self.register_counter, expression.span())?
                        .as_local();
                    push_instruction!(self, Instruction::Copy(value, saved), expression.span());
                    value = saved;
                }
                items.push(if spread {
                    Arg::Spread(value)
                } else {
                    Arg::Value(value)
                });
            }
            let list = self.arg_list(items, node.span)?;
            let destination = allocate_register(&mut self.register_counter, node.span)?.as_local();
            push_instruction!(
                self,
                Instruction::AConstSpread(list, destination),
                node.span
            );
            self.current_result = destination;
            return Ok(());
        }

        let mut items = Vec::with_capacity(node.value.len());
        let last_mutation = node.value.iter().rposition(Self::expression_may_mutate);
        for (index, member) in node.value.iter_mut().enumerate() {
            member.visit(self).await?;
            let mutates_later = last_mutation.is_some_and(|last| index < last);
            items.push(self.capture_result(mutates_later, member.span())?);
        }

        let register = allocate_register(&mut self.register_counter, node.span)?.as_local();
        self.current_result = register;
        for item in items.iter() {
            let instruction = Instruction::PushArrayItem(*item);
            push_instruction!(self, instruction, node.span);
        }
        push_instruction!(self, Instruction::AConst(register), node.span);

        Ok(())
    }

    async fn visit_class_init(&mut self, node: &mut ClassInitNode) -> Result<()> {
        let target = node.type_.resolved()?;
        let index = self.type_index(target, node.span)?;
        let instance = allocate_register(&mut self.register_counter, node.span)?.as_local();
        push_instruction!(self, Instruction::ClassConst(index, instance), node.span);
        for (name, value) in &mut node.initializers {
            value.visit(self).await?;
            push_instruction!(
                self,
                Instruction::MemberStore(self.current_result, instance, *name),
                value.span()
            );
        }
        self.current_result = instance;
        Ok(())
    }

    async fn visit_member(&mut self, node: &mut MemberNode) -> Result<()> {
        node.receiver.visit(self).await?;
        let result = allocate_register(&mut self.register_counter, node.span)?.as_local();
        push_instruction!(
            self,
            Instruction::MemberLoad(self.current_result, node.name, result),
            node.span
        );
        let target = crate::compiler::semantic::semantic_checks::member_type(node, &self.context)?;
        self.guard_class(result, target, node.span)?;
        self.current_result = result;
        Ok(())
    }

    async fn visit_compound_assignment(&mut self, node: &mut CompoundAssignmentNode) -> Result<()> {
        let ExpressionNode::Member(member) = &mut *node.lhs else {
            return Err(lpc_bug!(node.span, "compound target must be a member"));
        };
        let receiver = self.member_target(member).await?;
        let name = member.name;
        let old = allocate_register(&mut self.register_counter, node.span)?.as_local();
        push_instruction!(
            self,
            Instruction::MemberLoad(receiver, name, old),
            node.span
        );
        let result = allocate_register(&mut self.register_counter, node.span)?.as_local();
        let short = matches!(node.op, BinaryOperation::AndAnd | BinaryOperation::OrOr);
        let end = self.new_label("member-assignment-end");
        if short {
            let initial = if node.op == BinaryOperation::AndAnd {
                self.constant(LpcConstant::Int(0), node.span)?
            } else {
                old
            };
            push_instruction!(self, Instruction::Copy(initial, result), node.span);
            self.schedule_backpatch(&end, self.current_address())?;
            let jump = if node.op == BinaryOperation::AndAnd {
                Instruction::Jz(old, Address(0))
            } else {
                Instruction::Jnz(old, Address(0))
            };
            push_instruction!(self, jump, node.span);
        }
        node.rhs.visit(self).await?;
        if short {
            push_instruction!(
                self,
                Instruction::Copy(self.current_result, result),
                node.span
            );
            self.insert_label(end, self.current_address());
        } else {
            let instruction = self.choose_op_instruction(node.op, old, self.current_result, result);
            push_instruction!(self, instruction, node.span);
        }
        push_instruction!(
            self,
            Instruction::MemberStore(result, receiver, name),
            node.span
        );
        self.current_result = result;
        Ok(())
    }

    #[instrument(skip_all)]
    async fn visit_assignment(&mut self, node: &mut AssignmentNode) -> Result<()> {
        if node.is_compound
            && matches!(
                &*node.lhs,
                ExpressionNode::BinaryOp(BinaryOpNode {
                    op: BinaryOperation::Index,
                    ..
                })
            )
            && let ExpressionNode::BinaryOp(binary) = &mut *node.rhs
        {
            // The desugared RHS contains another copy of the target expression.
            return self
                .emit_compound_index_assignment(&mut node.lhs, &mut binary.r, binary.op, node.span)
                .await;
        }
        if let ExpressionNode::BinaryOp(BinaryOpNode {
            op: BinaryOperation::Index,
            l,
            r,
            ..
        }) = &mut *node.lhs
            && let ExpressionNode::Range(range) = &mut **r
        {
            return self
                .emit_slice_assignment(l, range, &mut node.rhs, node.span)
                .await;
        }
        if !node.is_compound
            && let ExpressionNode::BinaryOp(BinaryOpNode {
                op: BinaryOperation::Index,
                l,
                r,
                ..
            }) = &mut *node.lhs
            && l.has_assignment_owner()
            && matches!(
                node_type(l, &self.context)?,
                LpcType::String(false) | LpcType::Mixed(false)
            )
        {
            return self
                .emit_index_assignment(l, r, &mut node.rhs, node.span)
                .await;
        }
        if let ExpressionNode::Member(member) = &mut *node.lhs {
            let receiver = self.member_target(member).await?;
            node.rhs.visit(self).await?;
            push_instruction!(
                self,
                Instruction::MemberStore(self.current_result, receiver, member.name),
                node.span
            );
            return Ok(());
        }
        node.rhs.visit(self).await?;
        let rhs_result =
            self.capture_result(Self::expression_may_mutate(&node.lhs), node.rhs.span())?;
        let target = node_type(&node.lhs, &self.context)?;
        self.guard_class(rhs_result, target, node.span)?;
        let lhs = &mut *node.lhs;

        match lhs {
            ExpressionNode::Var(var) => {
                let lhs_result = if var.is_closure_arg_var() {
                    self.visit_var(var).await?;
                    self.current_result
                } else {
                    self.location_of(&var.name)?
                };
                trace!("assignment: lhs: {}, rhs: {}", lhs_result, rhs_result);

                let assign = Instruction::Copy(rhs_result, lhs_result);

                push_instruction!(self, assign, node.span);

                self.current_result = lhs_result;
            }
            ExpressionNode::BinaryOp(BinaryOpNode {
                op: BinaryOperation::Index,
                l,
                r,
                ..
            }) => {
                l.visit(self).await?;
                let var_result = self.current_result;
                let index_result = self.emit_index(var_result, r).await?;

                let store = Instruction::Store(rhs_result, var_result, index_result);

                push_instruction!(self, store, node.span);

                self.current_result = rhs_result;
            }
            x => {
                return Err(lpc_error!(
                    node.span,
                    "Attempt to assign to an invalid lvalue: `{}`",
                    x
                ));
            }
        }

        Ok(())
    }

    #[instrument(skip_all)]
    async fn visit_binary_op(&mut self, node: &mut BinaryOpNode) -> Result<()> {
        if node.op == BinaryOperation::AndAnd {
            // A loop re-enters with the last iteration's value still in the
            // result register.
            let end_label = self.new_label("andand-end");
            let reg_result = allocate_register(&mut self.register_counter, node.span)?.as_local();
            let zero = self.constant(LpcConstant::Int(0), node.span)?;
            push_instruction!(self, Instruction::Copy(zero, reg_result), node.span);

            self.emit_condition(&mut node.l, JumpWhen::False, &end_label)
                .await?;

            node.r.visit(self).await?;
            let instruction = Instruction::Copy(self.current_result, reg_result);
            push_instruction!(self, instruction, node.span);

            self.insert_label(end_label, self.current_address());
            self.current_result = reg_result;

            return Ok(());
        }

        node.l.visit(self).await?;
        let reg_left = self.current_result;

        // special handling for ops that require more than a single instruction
        match node.op {
            BinaryOperation::Index => {
                // Ranges need special handling that complicates this function otherwise, due to
                // the visit to node.r needing to handle multiple results.
                if let ExpressionNode::Range(range_node) = &mut *node.r {
                    self.emit_range(reg_left, range_node).await?;
                    return Ok(());
                }
            }
            BinaryOperation::OrOr => {
                // Handle short-circuit behavior
                let end_label = self.new_label("oror-end");

                let reg_result =
                    allocate_register(&mut self.register_counter, node.span)?.as_local();
                let instruction = Instruction::Copy(reg_left, reg_result);
                push_instruction!(self, instruction, node.span);

                self.schedule_backpatch(&end_label, self.current_address())?;
                let instruction = Instruction::Jnz(reg_result, Address(0));
                push_instruction!(self, instruction, node.span);

                node.r.visit(self).await?;
                let reg_right = self.current_result;
                let instruction = Instruction::Copy(reg_right, reg_result);
                push_instruction!(self, instruction, node.span);

                self.insert_label(end_label, self.current_address());
                self.current_result = reg_result;

                return Ok(());
            }
            BinaryOperation::Compose => {
                // This literally just sets up a call to the compose() efun, and
                // puts the result of it into a register.
                let reg_left =
                    self.capture_result(Self::expression_may_mutate(&node.r), node.l.span())?;
                node.r.visit(self).await?;
                let reg_right = self.current_result;
                let list =
                    self.arg_list(vec![Arg::Value(reg_left), Arg::Value(reg_right)], node.span)?;
                push_instruction!(
                    self,
                    Instruction::CallEfun(
                        u8::try_from(EFUN_PROTOTYPES.get_index_of("compose").unwrap())?,
                        list,
                    ),
                    node.span
                );

                let reg_result =
                    allocate_register(&mut self.register_counter, node.span)?.as_local();
                let instruction =
                    Instruction::Copy(RegisterVariant::Local(Register(0)), reg_result);
                push_instruction!(self, instruction, node.span);

                self.current_result = reg_result;

                return Ok(());
            }
            _ => { /* fallthrough */ }
        }

        let reg_left = self.capture_result(Self::expression_may_mutate(&node.r), node.l.span())?;
        let reg_right = if node.op == BinaryOperation::Index {
            self.emit_index(reg_left, &mut node.r).await?
        } else {
            node.r.visit(self).await?;
            self.current_result
        };

        let reg_result = allocate_register(&mut self.register_counter, node.span)?.as_local();
        self.current_result = reg_result;

        let instruction = self.choose_op_instruction(node.op, reg_left, reg_right, reg_result);
        push_instruction!(self, instruction, node.span);
        if node.op == BinaryOperation::Index
            && let LpcType::Class(id, true) = node_type(&node.l, &self.context)?
        {
            self.guard_class(reg_result, LpcType::Class(id, false), node.span)?;
        }

        Ok(())
    }

    #[instrument(skip_all)]
    async fn visit_catch(&mut self, node: &mut CatchNode) -> Result<()> {
        self.emit_catch(&mut node.body, node.span).await
    }

    #[instrument(skip_all)]
    async fn visit_break(&mut self, node: &mut BreakNode) -> Result<()> {
        if let Some(target) = self.jump_targets.last() {
            let label = target.break_target.clone();
            self.leave_catches(target.break_catch_depth, node.span);
            self.schedule_backpatch(&label, self.current_address())?;
            let instruction = Instruction::Jmp(0.into());
            push_instruction!(self, instruction, node.span);
            return Ok(());
        }

        Err(lpc_bug!(
            node.span,
            "`break` statement without a jump target?"
        ))
    }

    #[instrument(skip_all)]
    async fn visit_call_root(&mut self, node: &mut CallNode) -> Result<()> {
        let node_span = node.span();
        let CallChain::Root {
            ref mut receiver,
            ref name,
            ref namespace,
        } = node.chain
        else {
            return Err(lpc_bug!(node.span, "Invalid call chain"));
        };
        let has_receiver = receiver.is_some();

        if !has_receiver && name.as_str() == CATCH {
            let argument = node
                .arguments
                .first_mut()
                .ok_or_else(|| lpc_bug!(node.span, "catch has no expression"))?;
            return self.emit_catch(argument, node.span).await;
        }

        let argument_len = node.arguments.len();

        let last_mutation = node.arguments.iter().rposition(Self::expression_may_mutate);

        // Resolved before the arguments are visited: an implicit efun lvalue
        // is pushed as a cell, never evaluated.
        // A function-typed variable answers a bare name only.
        let calls_variable =
            namespace == &CallNamespace::Local && self.context.lookup_callable_var(name).is_some();
        let implicit_refs: Vec<bool> = if receiver.is_none() && !calls_variable {
            self.context
                .lookup_function_complete(name, namespace)
                .map(|f| {
                    let proto = f.as_ref();
                    (0..argument_len).map(|i| proto.is_ref_param(i)).collect()
                })
                .unwrap_or_default()
        } else {
            Vec::new()
        };

        // Visited before the pushes: a receiver that is itself a call would
        // consume the staged arguments.
        let receiver_result = match receiver {
            Some(rcvr) => {
                rcvr.visit(self).await?;
                Some(self.capture_result(last_mutation.is_some(), rcvr.span())?)
            }
            None => None,
        };

        let variable_result = if !has_receiver && calls_variable {
            self.current_result = self.location_of(name)?;
            Some(self.capture_result(last_mutation.is_some(), node.span)?)
        } else {
            None
        };

        let mut arg_results: Vec<Arg> = Vec::with_capacity(argument_len);
        let mut spread_seen = false;
        // Output targets retain their evaluated operands until writeback after the call.
        let mut write_backs: Vec<Instruction> = Vec::new();
        let lvalue_temps = node.lvalue_temps.clone();
        for (index, argument) in node.arguments.iter_mut().enumerate() {
            let mutates_later = last_mutation.is_some_and(|last| index < last);
            if let ExpressionNode::Spread(spread) = argument {
                spread.expr.visit(self).await?;
                let result = self.capture_result(mutates_later, spread.span)?;
                arg_results.push(Arg::Spread(result));
                spread_seen = true;
                continue;
            }
            if let Some((_, temp)) = lvalue_temps.iter().find(|(i, _)| *i == index) {
                let cell = self.location_of(temp)?;
                if !matches!(cell, RegisterVariant::Upvalue(_)) {
                    return Err(lpc_bug!(
                        node.span,
                        "hidden cell `{temp}` resolved to a register, not a cell"
                    ));
                }
                let (load, store) = match argument {
                    ExpressionNode::Member(member) => {
                        let receiver = self.member_target(member).await?;
                        (
                            Instruction::MemberLoad(receiver, member.name, cell),
                            Instruction::MemberStore(cell, receiver, member.name),
                        )
                    }
                    ExpressionNode::BinaryOp(BinaryOpNode {
                        op: BinaryOperation::Index,
                        l,
                        r,
                        ..
                    }) => {
                        l.visit(self).await?;
                        let container = self.current_result;
                        let key = self.emit_index(container, r).await?;
                        (
                            Instruction::Load(container, key, cell),
                            Instruction::Store(cell, container, key),
                        )
                    }
                    _ => {
                        return Err(lpc_bug!(
                            node.span,
                            "hidden cell `{temp}` has an invalid output target"
                        ));
                    }
                };
                push_instruction!(self, Instruction::NewUpvalue(cell), node.span);
                push_instruction!(self, load, node.span);
                arg_results.push(Arg::Ref(cell));
                write_backs.push(store);
                continue;
            }
            let by_ref = match argument {
                ExpressionNode::Ref(r) => Some((r.name, r.span)),
                // Positions past a spread are unknown until runtime, so no later `Var` is implicitly a ref.
                ExpressionNode::Var(v)
                    if !spread_seen && implicit_refs.get(index).copied().unwrap_or(false) =>
                {
                    Some((v.name, v.span))
                }
                _ => None,
            };
            match by_ref {
                Some((var_name, span)) => {
                    let loc = self.location_of(&var_name)?;
                    if matches!(loc, RegisterVariant::Local(_)) {
                        return Err(lpc_bug!(
                            span,
                            "`ref {}` resolved to a register, not a cell",
                            var_name
                        ));
                    }
                    arg_results.push(Arg::Ref(loc));
                }
                None => {
                    argument.visit(self).await?;
                    let result = self.capture_result(mutates_later, argument.span())?;
                    arg_results.push(Arg::Value(result));
                }
            }
        }

        if !has_receiver && name.as_str() == SIZEOF {
            let result = allocate_register(&mut self.register_counter, node.span)?.as_local();
            // `sizeof`'s arity is checked by the semantic walker, fatal before codegen runs.
            let arg = expect_value(*arg_results.first().unwrap(), node.span)?;
            let instruction = Instruction::Sizeof(arg, result);
            push_instruction!(self, instruction, node.span);
            self.current_result = result;

            return Ok(());
        }

        // The efun form's receiver and name are the instruction's operands,
        // not the callee's arguments.
        let efun_form = receiver_result.is_none() && name.as_str() == CALL_OTHER;
        let callee_args = if efun_form {
            arg_results.get(2..).unwrap_or_default().to_vec()
        } else {
            arg_results.clone()
        };
        let list = self.arg_list(callee_args, node.span)?;
        let instruction = {
            if let Some(receiver_result) = receiver_result {
                let name = LpcString::Static(*name);
                let name_register =
                    self.constant(LpcConstant::String(Arc::new(name)), node.span)?;

                Instruction::CallOther(receiver_result, name_register, list)
            } else if efun_form {
                debug_assert!(
                    arg_results.len() >= 2,
                    "CallOther requires at least 2 arguments, for the receiver and function name"
                );
                let receiver = expect_value(arg_results[0], node.span)?;
                let name_index = expect_value(arg_results[1], node.span)?;

                Instruction::CallOther(receiver, name_index, list)
            } else {
                if let Some(variable_result) = variable_result {
                    Instruction::CallFp(variable_result, list)
                } else {
                    let Some(func) = self.context.lookup_function_complete(name, namespace) else {
                        return Err(lpc_bug!(
                            node.span,
                            "Cannot find function during code gen: {}",
                            name
                        ));
                    };

                    match func {
                        Callee::Local(prototype) => {
                            if prototype.kind == FunctionKind::Closure {
                                return Err(lpc_bug!(
                                    node.span,
                                    "closure `{}` called by name",
                                    name
                                ));
                            }
                            let mangled = ustr(&prototype.mangle());
                            if namespace == &CallNamespace::Local {
                                Instruction::Call(mangled, list)
                            } else {
                                Instruction::CallQualified(mangled, list)
                            }
                        }
                        Callee::SimulEfun(_) => Instruction::CallSimulEfun(*name, list),
                        Callee::Efun(_) => {
                            let idx = EFUN_PROTOTYPES.get_index_of(name.as_str()).unwrap();
                            Instruction::CallEfun(u8::try_from(idx)?, list)
                        }
                    }
                }
            }
        };

        push_instruction!(self, instruction, node.span);

        let push_copy = |walker: &mut Self| -> Result<()> {
            let next_register =
                allocate_register(&mut walker.register_counter, node_span)?.as_local();

            push_instruction!(
                walker,
                Instruction::Copy(Register(0).as_local(), next_register),
                node_span
            );

            walker.current_result = next_register;
            Ok(())
        };

        // Take care of the result after the call returns.
        if has_receiver || calls_variable {
            push_copy(self)?;
        } else if let Some(func) = self.context.lookup_function_complete(name, namespace) {
            if func.as_ref().return_type == LpcType::Void {
                self.current_result = Register(0).as_local();
            } else {
                push_copy(self)?;
            }
        } else {
            return Err(lpc_bug!(
                node.span,
                "Unable to find the return type for `{}`. This is a weird issue that indicates \
                something very broken in the semantic checks, or that I'm not looking hard enough.",
                name
            ));
        }

        for store in write_backs {
            push_instruction!(self, store, node.span);
        }

        Ok(())
    }

    #[instrument(skip_all)]
    async fn visit_call_chain(&mut self, node: &mut CallNode) -> Result<()> {
        let CallChain::Node(chain_node) = &mut node.chain else {
            return Err(lpc_bug!(node.span, "Invalid call chain"));
        };

        chain_node.visit(self).await?;

        let last_mutation = node.arguments.iter().rposition(Self::expression_may_mutate);
        let fp_loc = self.capture_result(last_mutation.is_some(), node.span)?;

        let argument_len = node.arguments.len();
        let mut arg_results = Vec::with_capacity(argument_len);

        for (index, argument) in node.arguments.iter_mut().enumerate() {
            let mutates_later = last_mutation.is_some_and(|last| index < last);
            if let ExpressionNode::Spread(spread) = argument {
                spread.expr.visit(self).await?;
                let result = self.capture_result(mutates_later, spread.span)?;
                arg_results.push(Arg::Spread(result));
            } else {
                argument.visit(self).await?;
                let result = self.capture_result(mutates_later, argument.span())?;
                arg_results.push(Arg::Value(result));
            }
        }

        let list = self.arg_list(arg_results, node.span)?;
        push_instruction!(self, Instruction::CallFp(fp_loc, list), node.span);

        let next_register = allocate_register(&mut self.register_counter, node.span)?.as_local();

        push_instruction!(
            self,
            Instruction::Copy(Register(0).as_local(), next_register),
            node.span()
        );

        self.current_result = next_register;

        Ok(())
    }

    #[instrument(skip_all)]
    async fn visit_capture(
        &mut self,
        node: &mut crate::compiler::ast::capture_node::CaptureNode,
    ) -> Result<()> {
        node.expr.visit(self).await?;
        let result = allocate_register(&mut self.register_counter, node.span)?.as_local();
        // A local initialized from this value must not alias the hidden capture cell.
        push_instruction!(
            self,
            Instruction::Copy(self.current_result, result),
            node.span
        );
        self.current_result = result;
        Ok(())
    }

    #[instrument(skip_all)]
    async fn visit_closure(&mut self, node: &mut ClosureNode) -> Result<()> {
        let enclosing_catch_depth = std::mem::take(&mut self.catch_depth);
        let enclosing_jumps = std::mem::take(&mut self.jump_targets);
        let Some(prototype) = self.context.function_prototypes.get(&*node.name) else {
            return Err(lpc_error!(
                node.span,
                "closure prototype for {} not found",
                node.name
            ));
        };

        let arity = prototype.arity;
        let num_default_args = arity.num_default_args;

        let func = ProgramFunction::new(prototype.clone(), 0);
        debug_assert!(func.labels.is_some(), "labels are expected for codegen");

        self.function_stack.push(func);
        self.backpatch_maps.push(HashMap::new());

        let Some(scope_id) = node.scope_id else {
            return Err(lpc_error!(
                node.span,
                "closure scope for {} not found",
                node.name
            ));
        };

        self.register_counter.push();

        let declared_arg_locations = if let Some(parameters) = &node.parameters {
            self.visit_parameters(parameters).await?
        } else {
            Vec::new()
        };
        let declared_arg_count = RegisterSize::try_from(declared_arg_locations.len())?;

        self.closure_arg_locations.push(declared_arg_locations);

        let populate_defaults_index = self.setup_populate_defaults(node.span, num_default_args);

        let populate_argv_index = self.setup_populate_argv(
            node.flags.ellipsis(),
            node.variadic.as_deref(),
            node.span,
            declared_arg_count,
        )?;

        let start_label = self.new_label("closure-body-start");
        self.insert_label(&start_label, self.current_address());

        for expression in &mut node.body {
            expression.visit(self).await?;
        }

        if self.needs_implicit_return()? {
            let target = Register(0).as_local();
            // A skipped explicit return has no expression result to copy.
            if self.function_stack.last().unwrap().instructions.last() == Some(&Instruction::Ret) {
                self.default_result(node.span)?;
            } else if self.current_result != target {
                push_instruction!(
                    self,
                    Instruction::Copy(self.current_result, target),
                    node.span
                );
            }
            push_instruction!(self, Instruction::Ret, node.span);
        }

        let declared_arg_locations = self.closure_arg_locations.pop().unwrap();

        if num_default_args > 0
            && let Some(parameters) = &mut node.parameters
        {
            debug_assert!(populate_defaults_index.is_some());

            self.init_default_params(
                parameters,
                &declared_arg_locations,
                node.span,
                populate_defaults_index.unwrap(),
            )
            .await?;
        }

        {
            let func = self.function_stack.last_mut().unwrap();
            func.num_upvalues = self.context.scopes.get(scope_id).unwrap().num_upvalues;
            func.arg_locations = declared_arg_locations;
        }
        let func = self.finalize_function(populate_argv_index, node.span)?;

        // The mangled name carries the file, so inherited code keeps its own closures.
        let name = ustr(&func.mangle());

        self.functions.insert(func.mangle(), func.into());

        self.register_counter.pop();

        self.catch_depth = enclosing_catch_depth;
        self.jump_targets = enclosing_jumps;

        // At this point, the closure has been generated and stored.
        // We just need to store a reference to it in the current result.
        let location = allocate_register(&mut self.register_counter, node.span)?.as_local();
        self.current_result = location;

        // closures are just pointers to functions
        let instruction = Instruction::FunctionPtrConst {
            location,
            receiver: FunctionReceiver::Local,
            name,
        };

        push_instruction!(self, instruction, node.span);

        Ok(())
    }

    #[instrument(skip_all)]
    async fn visit_continue(&mut self, node: &mut ContinueNode) -> Result<()> {
        if let Some(JumpTarget {
            continue_target: Some((continue_target, catch_depth)),
            ..
        }) = self.jump_targets.last()
        {
            let label = continue_target.clone();
            self.leave_catches(*catch_depth, node.span);
            self.schedule_backpatch(&label, self.current_address())?;
            let instruction = Instruction::Jmp(Address(0));
            push_instruction!(self, instruction, node.span);
            return Ok(());
        }

        Err(lpc_error!(
            node.span,
            "`continue` statement without a jump target?"
        ))
    }

    #[instrument(skip_all)]
    async fn visit_decl(&mut self, node: &mut DeclNode) -> Result<()> {
        for init in &mut node.initializations {
            self.visit_var_init(init).await?;
        }

        Ok(())
    }

    #[instrument(skip_all)]
    async fn visit_do_while(&mut self, node: &mut DoWhileNode) -> Result<()> {
        let start_label = self.new_label("do-while-start");
        let end_label = self.new_label("do-while-end");
        let continue_label = self.new_label("do-while-continue");
        let jump_target =
            JumpTarget::new(end_label.clone(), continue_label.clone(), self.catch_depth);
        self.jump_targets.push(jump_target);

        let start_addr = self.current_address();
        self.insert_label(start_label.clone(), start_addr);

        node.body.visit(self).await?;

        let continue_addr = self.current_address();
        self.insert_label(continue_label, continue_addr);

        self.emit_condition(&mut node.condition, JumpWhen::True, &start_label)
            .await?;
        let end_addr = self.current_address();
        self.insert_label(end_label, end_addr);

        self.jump_targets.pop();
        Ok(())
    }

    #[instrument(skip_all)]
    async fn visit_float(&mut self, node: &mut FloatNode) -> Result<()> {
        self.current_result = self.constant(LpcConstant::Float(node.value), node.span)?;

        Ok(())
    }

    #[instrument(skip_all)]
    async fn visit_for(&mut self, node: &mut ForNode) -> Result<()> {
        if let Some(i) = &mut *node.initializer {
            i.visit(self).await?;
        }

        let start_label = self.new_label("for-start");
        let test_label = self.new_label("for-test");
        let end_label = self.new_label("for-end");
        let continue_label = self.new_label("for-continue");
        let jump_target =
            JumpTarget::new(end_label.clone(), continue_label.clone(), self.catch_depth);
        self.jump_targets.push(jump_target);

        self.emit_loop_entry(node.condition.as_ref(), &test_label, node.span)?;

        let start_addr = self.current_address();
        self.insert_label(start_label.clone(), start_addr);

        node.body.visit(self).await?;

        let continue_addr = self.current_address();
        self.insert_label(continue_label, continue_addr);

        if let Some(i) = &mut node.incrementer {
            i.visit(self).await?;
        }

        let test_addr = self.current_address();
        self.insert_label(test_label, test_addr);
        self.emit_loop_test(node.condition.as_mut(), &start_label, node.span)
            .await?;

        let end_addr = self.current_address();
        self.insert_label(end_label, end_addr);

        self.jump_targets.pop();
        Ok(())
    }

    #[instrument(skip_all)]
    async fn visit_foreach(&mut self, node: &mut ForEachNode) -> Result<()> {
        node.collection.visit(self).await?;
        // Rebinding the source variable must not redirect later element loads.
        let collection_location = self.save_result(node.collection.span())?;

        let index_location = self.assign_sym_location(FOREACH_INDEX)?;
        // Only the first run of the foreach gets the frame's NULL fill for its index.
        if self.inside_a_loop() {
            let zero = self.constant(LpcConstant::Int(0), node.span)?;
            push_instruction!(self, Instruction::Copy(zero, index_location), node.span);
        }
        let length_location = self.assign_sym_location(FOREACH_LENGTH)?;

        let instruction = Instruction::Sizeof(collection_location, length_location);
        push_instruction!(self, instruction, node.span);

        let locations = match &mut node.initializer {
            ForEachInit::Array(node) => {
                node.visit(self).await?;

                vec![self.current_result]
            }
            ForEachInit::Mapping { key, value } => {
                key.visit(self).await?;
                let key_result = self.current_result;
                value.visit(self).await?;
                vec![key_result, self.current_result]
            }
        };

        let start_label = self.new_label("foreach-start");
        let test_label = self.new_label("foreach-test");
        let end_label = self.new_label("foreach-end");
        let continue_label = self.new_label("foreach-continue");
        let jump_target =
            JumpTarget::new(end_label.clone(), continue_label.clone(), self.catch_depth);
        self.jump_targets.push(jump_target);

        self.emit_jump(&test_label, node.span)?;

        let start_addr = self.current_address();
        self.insert_label(start_label.clone(), start_addr);

        // assign next element(s) to the locations
        match &node.initializer {
            ForEachInit::Array(node) => {
                debug_assert!(locations.len() == 1);

                let instruction =
                    Instruction::Load(collection_location, index_location, locations[0]);
                push_instruction!(self, instruction, node.span);
                self.guard_class(locations[0], node.type_.resolved()?, node.span)?;
            }
            ForEachInit::Mapping { key, value } => {
                debug_assert!(locations.len() == 2);

                let instruction =
                    Instruction::LoadMappingKey(collection_location, index_location, locations[0]);
                push_instruction!(self, instruction, key.span());

                let instruction =
                    Instruction::Load(collection_location, locations[0], locations[1]);
                push_instruction!(self, instruction, value.span());
                self.guard_class(locations[0], key.type_.resolved()?, key.span)?;
                self.guard_class(locations[1], value.type_.resolved()?, value.span)?;
            }
        }

        node.body.visit(self).await?;

        let continue_addr = self.current_address();
        self.insert_label(continue_label, continue_addr);

        let instruction = Instruction::Inc(index_location);
        push_instruction!(self, instruction, node.span);

        let test_addr = self.current_address();
        self.insert_label(test_label, test_addr);
        self.emit_compare_jump(
            Comparison::Eq,
            index_location,
            length_location,
            JumpWhen::False,
            &start_label,
            node.span,
        )?;

        let end_addr = self.current_address();
        self.insert_label(end_label, end_addr);

        self.jump_targets.pop();
        Ok(())
    }

    #[instrument(skip_all)]
    async fn visit_function_def(&mut self, node: &mut FunctionDefNode) -> Result<()> {
        // Note we don't look to inherited files at all for this -
        // We're generating code for a function defined _in this object_
        let prototype = match self.context.function_prototypes.get(&*node.name) {
            Some(p) => p,
            None => {
                return Err(lpc_error!(
                    node.span,
                    "function prototype for {} not found",
                    node.name
                ));
            }
        };

        let arity = prototype.arity;
        let num_default_args = arity.num_default_args;

        let sym = ProgramFunction::new(prototype.clone(), 0);
        debug_assert!(sym.labels.is_some(), "labels are expected for codegen");

        self.function_stack.push(sym);
        self.backpatch_maps.push(HashMap::new());

        self.register_counter.push();

        self.context.scopes.goto_function(&node.name)?;
        let declared_arg_count = RegisterSize::try_from(node.parameters.len())?;
        let declared_arg_locations = self.visit_parameters(&node.parameters).await?;

        let populate_defaults_index = self.setup_populate_defaults(node.span, num_default_args);

        let populate_argv_index = self.setup_populate_argv(
            node.flags.ellipsis(),
            node.variadic.as_deref(),
            node.span,
            declared_arg_count,
        )?;

        let start_label = self.new_label("function-body-start");
        self.insert_label(&start_label, self.current_address());

        for expression in &mut node.body {
            expression.visit(self).await?;
        }

        if self.needs_implicit_return()? {
            let sym = self.function_stack.last().unwrap();
            if sym.return_type() != LpcType::Void {
                self.context.diagnostics.record(lpc_warning!(
                    node.span,
                    "non-void function does not return a value. defaulting to {}.",
                    LpcConstant::default_for(sym.return_type(), self.context.config.null_mode)
                ));
            }
            self.default_result(node.span)?;
            push_instruction!(self, Instruction::Ret, node.span);
        }

        debug_assert_eq!(declared_arg_count as usize, declared_arg_locations.len());

        if num_default_args > 0 {
            // always set when num_default_args > 0
            debug_assert!(populate_defaults_index.is_some());

            self.init_default_params(
                &mut node.parameters,
                &declared_arg_locations,
                node.span,
                populate_defaults_index.unwrap(),
            )
            .await?;
        }

        self.context.scopes.pop();
        {
            let func = self.function_stack.last_mut().unwrap();
            func.num_upvalues = self
                .context
                .scopes
                .function_scope(&node.name)
                .map_or(0, |scope| scope.num_upvalues);
            func.arg_locations = declared_arg_locations;
        }
        let func = self.finalize_function(populate_argv_index, node.span)?;
        self.functions.insert(func.mangle(), func.into());

        self.register_counter.pop();

        Ok(())
    }

    #[instrument(skip_all)]
    async fn visit_function_ptr(&mut self, node: &mut FunctionPtrNode) -> Result<()> {
        let receiver_mutates = matches!(
            &node.receiver,
            Some(FunctionPtrReceiver::Static(receiver)) if Self::expression_may_mutate(receiver)
        );
        let applied_arguments = self
            .visit_partial_arguments(&mut node.arguments, receiver_mutates)
            .await?;

        let receiver = if let Some(rcvr) = &mut node.receiver {
            // remote receiver, i.e. `call_other`
            match rcvr {
                FunctionPtrReceiver::Static(rcvr_node) => {
                    rcvr_node.visit(self).await?;
                    FunctionReceiver::Var(self.current_result)
                }

                // `&` used as the receiver
                FunctionPtrReceiver::Dynamic => FunctionReceiver::Dynamic,
            }
        } else if self.context.lookup_callable_var(&node.name).is_some() {
            // A function-typed variable shadows a function of the same name, as a bare-name call does.
            FunctionReceiver::Value(self.location_of(&node.name)?)
        } else {
            match self
                .context
                .lookup_function_complete(node.name, &CallNamespace::Local)
            {
                Some(Callee::Local(_)) => FunctionReceiver::Local,
                Some(Callee::SimulEfun(_)) => FunctionReceiver::SimulEfun,
                Some(Callee::Efun(_)) => FunctionReceiver::Efun,
                None => {
                    return Err(lpc_error!(
                        node.span,
                        "unknown call in function pointer: `{}`",
                        node.name
                    ));
                }
            }
        };

        self.stage_partial_arguments(&applied_arguments, node.span);

        let location = allocate_register(&mut self.register_counter, node.span)?.as_local();
        self.current_result = location;

        let instruction = Instruction::FunctionPtrConst {
            location,
            name: node.name,
            receiver,
        };

        push_instruction!(self, instruction, node.span);

        Ok(())
    }

    #[instrument(skip_all)]
    async fn visit_if(&mut self, node: &mut IfNode) -> Result<()> {
        let else_label = self.new_label("if-else");
        let end_label = self.new_label("if-end");

        self.emit_condition(&mut node.condition, JumpWhen::False, &else_label)
            .await?;

        node.body.visit(self).await?;

        if node.else_clause.is_some() {
            self.schedule_backpatch(&end_label, self.current_address())?;
            let instruction = Instruction::Jmp(Address(0));
            push_instruction!(self, instruction, node.span);
        }

        let addr = self.current_address();
        self.insert_label(else_label, addr);

        // Generate the else clause code if necessary
        if let Some(n) = &mut *node.else_clause {
            n.visit(self).await?;

            let addr = self.current_address();
            self.insert_label(end_label, addr);
        }

        Ok(())
    }

    #[instrument(skip_all)]
    async fn visit_nil(
        &mut self,
        node: &mut crate::compiler::ast::nil_node::NilNode,
    ) -> Result<()> {
        let value = if self.context.config.null_mode == NullMode::Distinct {
            LpcConstant::Nil
        } else {
            LpcConstant::Int(0)
        };
        self.current_result = self.constant(value, node.span)?;
        Ok(())
    }

    #[instrument(skip_all)]
    async fn visit_int(&mut self, node: &mut IntNode) -> Result<()> {
        self.current_result = self.constant(LpcConstant::Int(node.value), node.span)?;

        Ok(())
    }

    #[instrument(skip_all)]
    async fn visit_label(&mut self, node: &mut LabelNode) -> Result<()> {
        let Some(labels) = self.case_labels.last_mut() else {
            return Err(lpc_bug!(node.span, "a case label outside any `switch`"));
        };
        let Some(label) = labels.pop_front() else {
            return Err(lpc_bug!(
                node.span,
                "a case label the switch's collector did not find"
            ));
        };
        let address = self.current_address();
        self.insert_label(label, address);
        Ok(())
    }

    #[instrument(skip_all)]
    async fn visit_mapping(&mut self, node: &mut MappingNode) -> Result<()> {
        let mut items = Vec::with_capacity(node.value.len() * 2);
        let last_mutation = node.value.iter().rposition(|(key, value)| {
            Self::expression_may_mutate(key) || Self::expression_may_mutate(value)
        });

        for (index, (key, value)) in node.value.iter_mut().enumerate() {
            let later_pairs_mutate = last_mutation.is_some_and(|last| index < last);
            let value_mutates = Self::expression_may_mutate(value);
            key.visit(self).await?;
            items.push(self.capture_result(later_pairs_mutate || value_mutates, key.span())?);

            value.visit(self).await?;
            items.push(self.capture_result(later_pairs_mutate, value.span())?);
        }

        for item in items {
            // Just let the `array_items` vector do double duty.
            push_instruction!(self, Instruction::PushArrayItem(item), node.span);
        }

        let register = allocate_register(&mut self.register_counter, node.span)?.as_local();
        self.current_result = register;
        push_instruction!(self, Instruction::MapConst(register), node.span);

        Ok(())
    }

    #[instrument(skip_all)]
    async fn visit_operator(&mut self, node: &mut OperatorNode) -> Result<()> {
        let applied_arguments = self
            .visit_partial_arguments(&mut node.arguments, false)
            .await?;
        self.stage_partial_arguments(&applied_arguments, node.span);

        node.closure.visit(self).await
    }

    #[instrument(skip_all)]
    async fn visit_program(&mut self, program: &mut ProgramNode) -> Result<()> {
        self.context.scopes.goto_root();
        self.backpatch_maps.push(HashMap::new());

        // Partition global variable initializations vs everything else
        let (global_init, functions): (Vec<&mut AstNode>, Vec<&mut AstNode>) = program
            .body
            .iter_mut()
            .partition(|x| matches!(**x, AstNode::Decl(_)));

        // Hoist all global variables, and initialize them at the very start
        // of the program (i.e. at the time it's cloned)
        for node in global_init {
            node.visit(self).await?;
        }

        let mut ret = ReturnNode {
            value: None,
            span: None,
        };
        ret.visit(self).await?;

        let num_upvalues = self
            .context
            .scopes
            .current()
            .ok_or_else(|| lpc_bug!("global initializer has no scope"))?
            .num_upvalues;
        self.function_stack
            .last_mut()
            .ok_or_else(|| lpc_bug!("global initializer has no function"))?
            .num_upvalues = num_upvalues;
        let init_globals = self.finalize_function(None, None)?;
        debug_assert!(init_globals.name() == INIT_GLOBALS);
        let init_globals_name = ustr(&init_globals.mangle());
        debug_assert_eq!(init_globals_name, self.init_globals);
        self.functions
            .insert(init_globals.mangle(), init_globals.into());

        for node in functions {
            node.visit(self).await?;
        }

        self.initializer = Some(Arc::new(self.build_initializer(init_globals_name)?));

        self.context.scopes.pop();

        Ok(())
    }

    #[instrument(skip_all)]
    async fn visit_range(&mut self, node: &mut RangeNode) -> Result<()> {
        let mut result_left: Option<RegisterVariant> = None;
        let mut result_right: Option<RegisterVariant> = None;
        if let Some(expr) = &mut *node.l {
            expr.visit(self).await?;
            result_left = Some(self.current_result);
        }

        if let Some(expr) = &mut *node.r {
            expr.visit(self).await?;
            result_right = Some(self.current_result);
        }

        self.visit_range_results = Some((result_left, result_right));

        Ok(())
    }

    /// `visit_call_root` resolves every `ref` argument itself, before
    /// visiting it; reaching here means one slipped through outside a call.
    #[instrument(skip_all)]
    async fn visit_ref(&mut self, node: &mut RefNode) -> Result<()> {
        Err(lpc_bug!(node.span, "`ref` outside an argument list"))
    }

    #[instrument(skip_all)]
    async fn visit_return(&mut self, node: &mut ReturnNode) -> Result<()> {
        if let Some(expression) = &mut node.value {
            expression.visit(self).await?;
            let copy = Instruction::Copy(self.current_result, Register(0).as_local());
            push_instruction!(self, copy, expression.span());
        } else {
            self.default_result(node.span)?;
        }

        self.leave_catches(0, node.span);
        push_instruction!(self, Instruction::Ret, node.span);

        Ok(())
    }

    #[instrument(skip_all)]
    async fn visit_string(&mut self, node: &mut StringNode) -> Result<()> {
        let string = LpcString::Static(ustr(&node.value));
        self.current_result = self.constant(LpcConstant::String(Arc::new(string)), node.span)?;

        Ok(())
    }

    #[instrument(skip_all)]
    async fn visit_switch(&mut self, node: &mut SwitchNode) -> Result<()> {
        node.expression.visit(self).await?;
        let expr_result = self.current_result;

        // The default is tested last, whatever its source position.
        let cases = super::case_collector::collect_cases(&mut node.body).await?;
        let end_label = self.new_label("switch-end");
        let mut labels = VecDeque::with_capacity(cases.len());
        let mut default_label = None;
        for case in cases {
            let Some(mut case_expr) = case else {
                let label = self.new_label("switch-default");
                labels.push_back(label.clone());
                default_label = Some(label);
                continue;
            };
            let label = self.new_label("switch-case");
            labels.push_back(label.clone());

            case_expr.visit(self).await?;

            if let ExpressionNode::Range(range_node) = case_expr {
                let span = range_node.span;
                // An open end of the range is always satisfied.
                match self.visit_range_results.unwrap() {
                    (Some(low), Some(high)) => {
                        let miss = self.new_label("range-miss");
                        self.emit_compare_jump(
                            Comparison::Lt,
                            expr_result,
                            low,
                            JumpWhen::True,
                            &miss,
                            span,
                        )?;
                        self.emit_compare_jump(
                            Comparison::Lte,
                            expr_result,
                            high,
                            JumpWhen::True,
                            &label,
                            span,
                        )?;
                        self.insert_label(miss, self.current_address());
                    }
                    (Some(low), None) => self.emit_compare_jump(
                        Comparison::Gte,
                        expr_result,
                        low,
                        JumpWhen::True,
                        &label,
                        span,
                    )?,
                    (None, Some(high)) => self.emit_compare_jump(
                        Comparison::Lte,
                        expr_result,
                        high,
                        JumpWhen::True,
                        &label,
                        span,
                    )?,
                    (None, None) => self.emit_jump(&label, span)?,
                }
            } else {
                self.emit_compare_jump(
                    Comparison::Eq,
                    expr_result,
                    self.current_result,
                    JumpWhen::True,
                    &label,
                    node.span,
                )?;
            }
        }
        let fall_through = default_label.unwrap_or_else(|| end_label.clone());
        self.emit_jump(&fall_through, node.span)?;

        // `continue` inside a case belongs to the enclosing loop.
        let continue_target = self
            .jump_targets
            .last()
            .and_then(|target| target.continue_target.clone());
        self.jump_targets.push(JumpTarget {
            break_target: end_label.clone(),
            break_catch_depth: self.catch_depth,
            continue_target,
        });
        self.case_labels.push(labels);

        node.body.visit(self).await?;

        let leftovers = self.case_labels.pop().unwrap();
        if !leftovers.is_empty() {
            return Err(lpc_bug!(
                node.span,
                "the switch's collector found {} case label(s) its body did not emit",
                leftovers.len()
            ));
        }
        let end_address = self.current_address();
        self.insert_label(end_label, end_address);

        self.jump_targets.pop();

        Ok(())
    }

    #[instrument(skip_all)]
    async fn visit_ternary(&mut self, node: &mut TernaryNode) -> Result<()> {
        let result_reg = allocate_register(&mut self.register_counter, node.span)?.as_local();
        let else_label = self.new_label("ternary-else");
        let end_label = self.new_label("ternary-end");

        self.emit_condition(&mut node.condition, JumpWhen::False, &else_label)
            .await?;

        node.body.visit(self).await?;
        push_instruction!(
            self,
            Instruction::Copy(self.current_result, result_reg),
            node.span
        );

        self.schedule_backpatch(&end_label, self.current_address())?;
        let instruction = Instruction::Jmp(Address(0));
        push_instruction!(self, instruction, node.span);

        let else_addr = self.current_address();
        self.insert_label(else_label, else_addr);

        node.else_clause.visit(self).await?;
        push_instruction!(
            self,
            Instruction::Copy(self.current_result, result_reg),
            node.span
        );

        let end_addr = self.current_address();
        self.insert_label(end_label, end_addr);

        self.current_result = result_reg;
        Ok(())
    }

    #[instrument(skip_all)]
    async fn visit_cast(&mut self, node: &mut CastNode) -> Result<()> {
        node.expr.visit(self).await?;
        let location = self.current_result;

        let reg_result = allocate_register(&mut self.register_counter, node.span)?.as_local();
        let target = node.type_.resolved()?;
        let index = self.type_index(target, node.span)?;
        let instruction = Instruction::Cast(location, index, reg_result);
        push_instruction!(self, instruction, node.span);

        self.current_result = reg_result;
        Ok(())
    }

    #[instrument(skip_all)]
    async fn visit_unary_op(&mut self, node: &mut UnaryOpNode) -> Result<()> {
        if matches!(node.op, UnaryOperation::Inc | UnaryOperation::Dec)
            && let ExpressionNode::Member(member) = &mut *node.expr
        {
            let receiver = self.member_target(member).await?;
            let value = allocate_register(&mut self.register_counter, node.span)?.as_local();
            push_instruction!(
                self,
                Instruction::MemberLoad(receiver, member.name, value),
                node.span
            );
            let result = if node.is_post {
                let before = allocate_register(&mut self.register_counter, node.span)?.as_local();
                push_instruction!(self, Instruction::Copy(value, before), node.span);
                before
            } else {
                value
            };
            let step = if node.op == UnaryOperation::Inc {
                Instruction::Inc(value)
            } else {
                Instruction::Dec(value)
            };
            push_instruction!(self, step, node.span);
            push_instruction!(
                self,
                Instruction::MemberStore(value, receiver, member.name),
                node.span
            );
            self.current_result = result;
            return Ok(());
        }

        if matches!(node.op, UnaryOperation::Inc | UnaryOperation::Dec)
            && let ExpressionNode::BinaryOp(BinaryOpNode {
                op: BinaryOperation::Index,
                l,
                r,
                ..
            }) = &mut *node.expr
            && !matches!(**r, ExpressionNode::Range(_))
        {
            return self
                .step_element(l, r, node.op, node.is_post, node.span)
                .await;
        }

        node.expr.visit(self).await?;
        let location = self.current_result;

        self.current_result = match node.op {
            UnaryOperation::FromEnd => {
                return Err(lpc_bug!(
                    node.span,
                    "Reverse index outside an index or slice"
                ));
            }
            UnaryOperation::Negate => {
                let reg_result =
                    allocate_register(&mut self.register_counter, node.span)?.as_local();

                let instruction = Instruction::Negate(location, reg_result);
                push_instruction!(self, instruction, node.span);

                reg_result
            }
            UnaryOperation::Inc | UnaryOperation::Dec => {
                let instruction = if node.op == UnaryOperation::Inc {
                    Instruction::Inc(location)
                } else {
                    Instruction::Dec(location)
                };

                if node.is_post {
                    // TODO: only copy if pre-operation value is needed elsewhere
                    let temp = allocate_register(&mut self.register_counter, node.span)?.as_local();
                    let copy = Instruction::Copy(location, temp);
                    push_instruction!(self, copy, node.span);
                    push_instruction!(self, instruction, node.span);
                    temp
                } else {
                    push_instruction!(self, instruction, node.span);
                    location
                }
            }
            UnaryOperation::Bang => {
                let reg_result =
                    allocate_register(&mut self.register_counter, node.span)?.as_local();

                let instruction = Instruction::Not(location, reg_result);
                push_instruction!(self, instruction, node.span);

                reg_result
            }
            UnaryOperation::BitwiseNot => {
                let reg_result =
                    allocate_register(&mut self.register_counter, node.span)?.as_local();

                let instruction = Instruction::BitwiseNot(location, reg_result);
                push_instruction!(self, instruction, node.span);

                reg_result
            }
        };

        Ok(())
    }

    #[instrument(skip_all)]
    async fn visit_var(&mut self, node: &mut VarNode) -> Result<()> {
        if node.is_closure_arg_var() {
            let idx = closure_arg_number(node.name)?;
            let Some(loc) = self
                .closure_arg_locations
                .last()
                .and_then(|locs| locs.get((idx - 1) as usize))
                .copied()
            else {
                return Err(lpc_bug!(
                    node.span,
                    "positional `{}` is not a parameter of its closure",
                    node.name
                ));
            };
            self.current_result = loc;

            return Ok(());
        }

        if node.function_name {
            let mut fptr_node = FunctionPtrNode {
                receiver: None,
                arguments: None,
                name: node.name,
                span: node.span,
            };

            return self.visit_function_ptr(&mut fptr_node).await;
        }

        if self.context.lookup_var(node.name).is_none() {
            return Err(lpc_error!(
                node.span,
                "Unable to find symbol `{}`",
                node.name
            ));
        }

        self.current_result = self.location_of(&node.name)?;
        let target = self.context.lookup_var(node.name).unwrap().type_;
        self.guard_class(self.current_result, target, node.span)?;

        Ok(())
    }

    #[instrument(skip_all)]
    async fn visit_var_init(&mut self, node: &mut VarInitNode) -> Result<()> {
        let symbol = self.context.lookup_var(node.name);

        let Some(sym) = symbol else {
            return Err(lpc_error!(
                node.span,
                "Missing symbol, that somehow passed semantic checks?: {}",
                node.name
            ));
        };

        let global = sym.is_global();
        let upvalue = sym.upvalue;

        // Before the initializer runs, so a closure inside it captures the new cell.
        if upvalue {
            let Some(cell) = sym.location else {
                return Err(lpc_bug!(
                    node.span,
                    "captured `{}` was never given a cell",
                    node.name
                ));
            };
            push_instruction!(self, Instruction::NewUpvalue(cell), node.span());
        }

        if node.value.is_some() && self.context.config.null_mode == NullMode::Distinct {
            let location = self.assign_sym_location(&node.name)?;
            let value =
                LpcConstant::default_for(node.type_.resolved()?, self.context.config.null_mode);
            let default = self.constant(value, node.span())?;
            push_instruction!(self, Instruction::Copy(default, location), node.span());
        }

        let current_register = if let Some(expression) = &mut node.value {
            expression.visit(self).await?;
            self.guard_class(self.current_result, node.type_.resolved()?, node.span)?;
            // A read of the variable inside the initializer already gave it a location.
            let assigned = self
                .context
                .lookup_var(node.name)
                .and_then(|sym| sym.location);

            // TODO: This whole thing sucks. We'd rather have the `expression.visit()` call
            //       above put the result into the correct location directly.
            if let Some(next_register) = assigned {
                trace!("Copying into {:?}", next_register);
                push_instruction!(
                    self,
                    Instruction::Copy(self.current_result, next_register),
                    node.span()
                );
                next_register
            } else if global {
                let next_register =
                    allocate_register(&mut self.global_counter, node.span)?.as_global();

                trace!("Copying global to {:?}", next_register);
                push_instruction!(
                    self,
                    Instruction::Copy(self.current_result, next_register),
                    node.span()
                );

                next_register
            } else if upvalue {
                return Err(lpc_bug!(
                    node.span,
                    "captured `{}` was never given a cell",
                    node.name
                ));
            } else if matches!(
                expression,
                ExpressionNode::Var(_)
                    | ExpressionNode::Assignment(_)
                    | ExpressionNode::CommaExpression(_)
                    | ExpressionNode::UnaryOp(UnaryOpNode {
                        op: UnaryOperation::Inc | UnaryOperation::Dec,
                        is_post: false,
                        ..
                    })
            ) || !matches!(self.current_result, RegisterVariant::Local(Register(1..)))
            {
                // Expression results may still name another variable's storage.
                let next_register =
                    allocate_register(&mut self.register_counter, node.span)?.as_local();
                trace!("Copying var to {:?}", next_register);
                push_instruction!(
                    self,
                    Instruction::Copy(self.current_result, next_register),
                    node.span()
                );
                next_register
            } else {
                self.current_result
            }
        } else {
            let location = self.assign_sym_location(&node.name)?;
            // Only the first run of a declaration gets the frame's NULL fill.
            if self.context.config.null_mode == NullMode::Distinct
                || (!global && !upvalue && self.inside_a_loop())
            {
                let value =
                    LpcConstant::default_for(node.type_.resolved()?, self.context.config.null_mode);
                let zero = self.constant(value, node.span())?;
                push_instruction!(self, Instruction::Copy(zero, location), node.span());
            }
            location
        };

        self.current_result = current_register;

        if let Some(sym) = self.context.lookup_var_mut(node.name) {
            sym.location = Some(current_register);

            if let Some(func) = self.function_stack.last_mut() {
                func.local_variables.push(sym.clone())
            }
        }

        Ok(())
    }

    #[instrument(skip_all)]
    async fn visit_while(&mut self, node: &mut WhileNode) -> Result<()> {
        let start_label = self.new_label("while-start");
        let test_label = self.new_label("while-test");
        let end_label = self.new_label("while-end");
        self.jump_targets.push(JumpTarget::new(
            end_label.clone(),
            test_label.clone(),
            self.catch_depth,
        ));

        self.emit_loop_entry(Some(&node.condition), &test_label, node.span)?;

        let start_addr = self.current_address();
        self.insert_label(start_label.clone(), start_addr);

        node.body.visit(self).await?;

        let test_addr = self.current_address();
        self.insert_label(test_label, test_addr);
        self.emit_loop_test(Some(&mut node.condition), &start_label, node.span)
            .await?;

        let end_addr = self.current_address();
        self.insert_label(end_label, end_addr);

        self.jump_targets.pop();
        Ok(())
    }
}

impl Default for CodegenWalker {
    fn default() -> Self {
        // The local counter starts at 1, as r0 is reserved for return values.
        let register_counter = RegisterCounter::new(1);
        let global_counter = RegisterCounter::new(0);

        Self {
            function_stack: vec![],
            backpatch_maps: vec![],
            constant_keys: vec![],
            label_count: 0,
            functions: Default::default(),
            initializer: None,
            init_globals: Ustr::default(),
            current_result: RegisterVariant::Local(Register(0)),
            register_counter,
            global_counter,
            context: Default::default(),
            jump_targets: vec![],
            catch_depth: 0,
            case_labels: vec![],
            visit_range_results: None,
            closure_arg_locations: vec![],
        }
    }
}

#[cfg(test)]
mod tests {
    use std::sync::Arc;

    use claims::assert_some;
    use lpc_rs_asm::instruction::Comparison;
    use lpc_rs_asm::instruction::Instruction::*;
    use lpc_rs_core::{lpc_path::LpcPath, lpc_type::LpcType};
    use lpc_rs_errors::{Result, span::Span};

    use super::*;
    use crate::test_support::CompileThrough;
    use crate::{
        compiler::{
            ast::{
                ast_node::AstNode, block_node::BlockNode,
                comma_expression_node::CommaExpressionNode, expression_node::ExpressionNode,
            },
            codegen::{
                codegen_walker::CodegenWalker, function_prototype_walker::FunctionPrototypeWalker,
                scope_walker::ScopeWalker,
            },
            lexer::LexWrapper,
        },
        interpreter::program::Program,
        lpc_parser,
        test_support::factories::*,
    };

    const LIB_DIR: &str = "./tests/fixtures/code";

    /// The `CallEfun` for `name`; the index is the efun's position in the ABI.
    fn call_efun(name: &str, list: ArgList) -> Instruction {
        CallEfun(
            u8::try_from(EFUN_PROTOTYPES.get_index_of(name).unwrap()).unwrap(),
            list,
        )
    }

    fn default_walker() -> CodegenWalker {
        let mut walker = CodegenWalker::default();
        walker.setup_init();

        // Both functions below are planted with the default kind: the
        // instruction follows from where the name is found, not from the kind.
        let path = LpcPath::new_in_game("/secure/simul_efuns", "/", LIB_DIR);
        let mut prog = Program::new(path);
        prog.functions.insert(
            "simul_efun".into(),
            ProgramFunction::new(
                FunctionPrototypeBuilder::default()
                    .name("simul_efun")
                    .filename(Arc::new("/secure/simul_efuns".into()))
                    .return_type(LpcType::Void)
                    .build()
                    .unwrap(),
                0,
            )
            .into(),
        );
        walker.context.simul_efuns = Some(prog.into());

        walker.context.function_prototypes.insert(
            "local_function".into(),
            FunctionPrototypeBuilder::default()
                .name("local_function")
                .filename(Arc::new("/test/local.c".into()))
                .return_type(LpcType::Void)
                .build()
                .unwrap(),
        );

        walker
    }

    #[test]
    fn allocation_exhaustion_reports_the_source_span_without_advancing() {
        let span = Some(Span::new(0, 3..8));
        let mut counter = RegisterCounter::new(1);
        counter.set(RegisterSize::MAX - 1);

        assert_eq!(
            allocate_register(&mut counter, span).unwrap(),
            Register(RegisterSize::MAX - 1)
        );
        let error = allocate_register(&mut counter, span).unwrap_err();

        assert_eq!(error.span(), span);
        assert!(!error.is_bug());
        assert_eq!(
            error.message(),
            "register allocation limit of 65535 exceeded"
        );
        assert_eq!(counter.number_emitted(), RegisterSize::MAX - 1);
    }

    #[test]
    fn exhausted_symbol_allocation_keeps_the_symbol_unassigned() {
        for global in [false, true] {
            let mut context = CompilationContext::default();
            context.scopes.push_new();
            if !global {
                context.scopes.push_new();
            }
            let scope_id = context.scopes.current().unwrap().id;
            let mut walker = CodegenWalker::new(context);
            let span = Some(Span::new(0, 4..9));
            insert_symbol(
                &mut walker,
                Symbol {
                    scope_id,
                    span,
                    ..Symbol::new("value", LpcType::Int(false))
                },
            );
            if global {
                walker.global_counter.set(RegisterSize::MAX);
            } else {
                walker.register_counter.set(RegisterSize::MAX);
            }

            let error = walker.assign_sym_location("value").unwrap_err();

            assert_eq!(error.span(), span);
            assert!(!error.is_bug());
            assert_eq!(walker.context.lookup_var("value").unwrap().location, None);
        }
    }

    #[test]
    fn saving_a_result_propagates_allocation_failure_before_emitting_code() {
        let mut walker = default_walker();
        walker.register_counter.set(RegisterSize::MAX);
        let span = Some(Span::new(0, 4..9));
        let address = walker.current_address();

        let error = walker.save_result(span).unwrap_err();

        assert_eq!(error.span(), span);
        assert_eq!(walker.current_address(), address);
    }

    #[tokio::test]
    async fn array_members_propagate_the_original_allocation_failure() {
        let mut walker = default_walker();
        walker.register_counter.set(RegisterSize::MAX);
        let child_span = Some(Span::new(0, 3..5));
        let mut array = ArrayNode {
            value: vec![ExpressionNode::UnaryOp(UnaryOpNode {
                expr: Box::new(ExpressionNode::from(1)),
                op: UnaryOperation::Negate,
                is_post: false,
                span: child_span,
            })],
            span: Some(Span::new(0, 0..8)),
        };

        let error = walker.visit_array(&mut array).await.unwrap_err();

        assert_eq!(error.span(), child_span);
    }

    async fn walk_prog(prog: &str) -> CodegenWalker {
        walk_code(prog).await.expect("failed to walk.")
    }

    async fn walk_code(code: &str) -> Result<CodegenWalker> {
        CodegenWalker::compile_through(code).await
    }

    fn walker_function_instructions<T>(walker: &mut CodegenWalker, name: T) -> Vec<Instruction>
    where
        T: AsRef<str>,
    {
        let function = walker
            .functions
            .values()
            .find(|f| f.name() == name.as_ref())
            .unwrap();
        function.instructions.clone()
    }

    fn walker_init_instructions(walker: &mut CodegenWalker) -> Vec<Instruction> {
        walker.function_stack.last().unwrap().instructions.clone()
    }

    /// The instructions of the program's own global initializer.
    async fn generate_init_instructions(prog: &str) -> Vec<Instruction> {
        let walker = walk_prog(prog).await;
        walker
            .functions
            .values()
            .find(|f| f.name() == INIT_GLOBALS)
            .unwrap()
            .instructions
            .clone()
    }

    fn find_function<'a, K, S>(
        map: &'a IndexMap<K, crate::interpreter::program::Function, S>,
        name: &str,
    ) -> Option<&'a Arc<ProgramFunction>> {
        map.values().find(|f| f.name() == name).map(|f| &f.code)
    }

    #[tokio::test]
    async fn test_visit_array_populates_the_instructions() {
        let mut walker = default_walker();

        let mut arr = ArrayNode::new(vec![
            ExpressionNode::from(123),
            ExpressionNode::from("foo"),
            ExpressionNode::from(vec![ExpressionNode::from(666)]),
        ]);

        let _ = walker.visit_array(&mut arr).await;

        let expected = vec![
            PushArrayItem(RegisterVariant::Constant(Register(2))),
            AConst(RegisterVariant::Local(Register(1))),
            PushArrayItem(RegisterVariant::Constant(Register(0))),
            PushArrayItem(RegisterVariant::Constant(Register(1))),
            PushArrayItem(RegisterVariant::Local(Register(1))),
            AConst(RegisterVariant::Local(Register(2))),
        ];

        assert_eq!(walker_init_instructions(&mut walker), expected);
    }

    mod test_visit_assignment {
        use super::*;

        #[tokio::test]
        async fn test_populates_the_instructions_for_globals() {
            let mut context = CompilationContext::default();
            context.scopes.push_new();
            let mut walker = CodegenWalker::new(context);

            let sym = Symbol {
                name: "marf".to_string(),
                type_: LpcType::Int(false),
                location: Some(RegisterVariant::Global(Register(666))),
                ..Default::default()
            };
            insert_symbol(&mut walker, sym);

            let mut node = AssignmentNode {
                is_compound: false,
                lhs: Box::new(ExpressionNode::Var(VarNode {
                    name: ustr("marf"),
                    span: None,
                    global: true,
                    function_name: false,
                })),
                rhs: Box::new(ExpressionNode::Int(IntNode::new(-12))),
                span: None,
            };

            let _ = walker.visit_assignment(&mut node).await;
            assert_eq!(
                walker_init_instructions(&mut walker),
                [Copy(
                    RegisterVariant::Constant(Register(0)),
                    RegisterVariant::Global(Register(666))
                )]
            );
        }

        #[tokio::test]
        async fn test_populates_the_instructions_for_locals() {
            let mut context = CompilationContext::default();
            context.scopes.push_new();
            let local_id = context.scopes.push_new();
            let mut walker = CodegenWalker::new(context);

            let sym = Symbol {
                name: "marf".to_string(),
                type_: LpcType::Int(false),
                location: Some(RegisterVariant::Local(Register(666))),
                scope_id: Some(local_id),
                ..Default::default()
            };

            insert_symbol(&mut walker, sym);

            let mut node = AssignmentNode {
                is_compound: false,
                lhs: Box::new(ExpressionNode::Var(VarNode::new("marf"))),
                rhs: Box::new(ExpressionNode::Int(IntNode::new(-12))),
                span: None,
            };

            let _ = walker.visit_assignment(&mut node).await;
            assert_eq!(
                walker_init_instructions(&mut walker),
                [Copy(
                    RegisterVariant::Constant(Register(0)),
                    RegisterVariant::Local(Register(666))
                )]
            );
        }

        #[tokio::test]
        async fn test_populates_the_instructions_for_array_items() {
            let mut context = CompilationContext::default();
            context.scopes.push_new();
            let local_id = context.scopes.push_new();
            let mut walker = CodegenWalker::new(context);

            let sym = Symbol {
                name: "marf".to_string(),
                type_: LpcType::Int(true),
                location: Some(RegisterVariant::Local(Register(666))),
                scope_id: Some(local_id),
                ..Default::default()
            };

            insert_symbol(&mut walker, sym);

            let mut node = AssignmentNode {
                is_compound: false,
                lhs: Box::new(ExpressionNode::BinaryOp(BinaryOpNode {
                    l: Box::new(ExpressionNode::from(VarNode::new("marf"))),
                    r: Box::new(ExpressionNode::from(1)),
                    op: BinaryOperation::Index,
                    span: None,
                })),
                rhs: Box::new(ExpressionNode::from(-12)),
                span: None,
            };

            let _ = walker.visit_assignment(&mut node).await;
            assert_eq!(
                walker_init_instructions(&mut walker),
                [Store(
                    RegisterVariant::Constant(Register(0)),
                    RegisterVariant::Local(Register(666)),
                    RegisterVariant::Constant(Register(1))
                )]
            );
        }
    }

    mod test_binary_op {
        use lpc_rs_asm::instruction::Instruction::{Add, Jnz, Load, Mul, Range};

        use super::*;

        #[tokio::test]
        async fn populates_the_instructions_for_ints() {
            let mut walker = default_walker();

            let mut node = BinaryOpNode {
                l: Box::new(ExpressionNode::Int(IntNode::new(666))),
                r: Box::new(ExpressionNode::BinaryOp(BinaryOpNode {
                    l: Box::new(ExpressionNode::Int(IntNode::new(123))),
                    r: Box::new(ExpressionNode::Int(IntNode::new(456))),
                    op: BinaryOperation::Add,
                    span: None,
                })),
                op: BinaryOperation::Mul,
                span: None,
            };

            let _ = walker.visit_binary_op(&mut node).await;

            let expected = vec![
                Add(
                    RegisterVariant::Constant(Register(1)),
                    RegisterVariant::Constant(Register(2)),
                    RegisterVariant::Local(Register(1)),
                ),
                Mul(
                    RegisterVariant::Constant(Register(0)),
                    RegisterVariant::Local(Register(1)),
                    RegisterVariant::Local(Register(2)),
                ),
            ];

            assert_eq!(walker_init_instructions(&mut walker), expected);
        }

        #[tokio::test]
        async fn populates_the_instructions_for_floats() {
            let mut context = CompilationContext::default();
            context.scopes.push_new();
            let mut sym = Symbol::new("foo", LpcType::Float(false));
            sym.location = Some(RegisterVariant::Local(Register(9)));
            context.scopes.current_mut().unwrap().insert(sym);

            let mut walker = CodegenWalker::new(context);

            let mut node = BinaryOpNode {
                l: Box::new(ExpressionNode::Float(FloatNode::new(123.45))),
                r: Box::new(ExpressionNode::BinaryOp(BinaryOpNode {
                    l: Box::new(ExpressionNode::Var(VarNode {
                        name: ustr("foo"),
                        span: None,
                        global: false,
                        function_name: false,
                    })),
                    r: Box::new(ExpressionNode::Int(IntNode::new(456))),
                    op: BinaryOperation::Mul,
                    span: None,
                })),
                op: BinaryOperation::Add,
                span: None,
            };

            let _ = walker.visit_binary_op(&mut node).await;

            let expected = vec![
                Mul(
                    RegisterVariant::Local(Register(9)),
                    RegisterVariant::Constant(Register(1)),
                    RegisterVariant::Local(Register(1)),
                ),
                Add(
                    RegisterVariant::Constant(Register(0)),
                    RegisterVariant::Local(Register(1)),
                    RegisterVariant::Local(Register(2)),
                ),
            ];

            assert_eq!(walker_init_instructions(&mut walker), expected);
        }

        #[tokio::test]
        async fn populates_the_instructions_for_strings() {
            let mut walker = default_walker();

            let mut node = BinaryOpNode {
                l: Box::new(ExpressionNode::String(StringNode::new("foo"))),
                r: Box::new(ExpressionNode::BinaryOp(BinaryOpNode {
                    l: Box::new(ExpressionNode::String(StringNode::new("bar"))),
                    r: Box::new(ExpressionNode::String(StringNode::new("baz"))),
                    op: BinaryOperation::Add,
                    span: None,
                })),
                op: BinaryOperation::Add,
                span: None,
            };

            let _ = walker.visit_binary_op(&mut node).await;

            let expected = vec![
                Add(
                    RegisterVariant::Constant(Register(1)),
                    RegisterVariant::Constant(Register(2)),
                    RegisterVariant::Local(Register(1)),
                ),
                Add(
                    RegisterVariant::Constant(Register(0)),
                    RegisterVariant::Local(Register(1)),
                    RegisterVariant::Local(Register(2)),
                ),
            ];

            assert_eq!(walker_init_instructions(&mut walker), expected);
        }

        #[tokio::test]
        async fn populates_the_instructions_for_arrays() {
            let mut walker = default_walker();

            let mut node = BinaryOpNode {
                l: Box::new(ExpressionNode::from(vec![ExpressionNode::from(123)])),
                r: Box::new(ExpressionNode::from(vec![ExpressionNode::from(456)])),
                op: BinaryOperation::Add,
                span: None,
            };

            let _ = walker.visit_binary_op(&mut node).await;

            let expected = vec![
                PushArrayItem(RegisterVariant::Constant(Register(0))),
                AConst(RegisterVariant::Local(Register(1))),
                PushArrayItem(RegisterVariant::Constant(Register(1))),
                AConst(RegisterVariant::Local(Register(2))),
                Add(
                    RegisterVariant::Local(Register(1)),
                    RegisterVariant::Local(Register(2)),
                    RegisterVariant::Local(Register(3)),
                ),
            ];

            assert_eq!(walker_init_instructions(&mut walker), expected);
        }

        #[tokio::test]
        async fn populates_the_instructions_for_indexes() {
            let context = CompilationContext::default();
            let mut walker = CodegenWalker::new(context);

            let mut node = BinaryOpNode {
                l: Box::new(ExpressionNode::from(vec![ExpressionNode::from(123)])),
                r: Box::new(ExpressionNode::from(0)),
                op: BinaryOperation::Index,
                span: None,
            };

            let _ = walker.visit_binary_op(&mut node).await;

            let expected = vec![
                PushArrayItem(RegisterVariant::Constant(Register(0))),
                AConst(RegisterVariant::Local(Register(1))),
                Load(
                    RegisterVariant::Local(Register(1)),
                    RegisterVariant::Constant(Register(1)),
                    RegisterVariant::Local(Register(2)),
                ),
            ];

            assert_eq!(walker_init_instructions(&mut walker), expected);
        }

        #[tokio::test]
        async fn populates_the_instructions_for_slices() {
            let mut walker = default_walker();

            let mut node = BinaryOpNode {
                l: Box::new(ExpressionNode::from(vec![ExpressionNode::from(123)])),
                r: Box::new(ExpressionNode::Range(RangeNode {
                    l: Box::new(Some(ExpressionNode::from(1))),
                    r: Box::new(None),
                    span: None,
                })),
                op: BinaryOperation::Index,
                span: None,
            };

            let _ = walker.visit_binary_op(&mut node).await;

            let expected = vec![
                PushArrayItem(RegisterVariant::Constant(Register(0))),
                AConst(RegisterVariant::Local(Register(1))),
                Range(
                    RegisterVariant::Local(Register(1)),
                    RegisterVariant::Constant(Register(1)),
                    RegisterVariant::Constant(Register(2)),
                    RegisterVariant::Local(Register(2)),
                ),
            ];

            assert_eq!(walker_init_instructions(&mut walker), expected);
        }

        #[tokio::test]
        async fn populates_the_instructions_for_andand_expressions() {
            let mut walker = default_walker();
            walker.backpatch_maps.push(HashMap::new());

            let mut node = BinaryOpNode {
                l: Box::new(ExpressionNode::from(123)),
                r: Box::new(ExpressionNode::from("marf!")),
                op: BinaryOperation::AndAnd,
                span: None,
            };

            let _ = walker.visit_binary_op(&mut node).await;

            // A literal-true left operand needs no jump.
            let expected = vec![
                Copy(
                    RegisterVariant::Constant(Register(0)),
                    RegisterVariant::Local(Register(1)),
                ),
                Copy(
                    RegisterVariant::Constant(Register(1)),
                    RegisterVariant::Local(Register(1)),
                ),
            ];

            assert_eq!(walker_init_instructions(&mut walker), expected);
        }

        #[tokio::test]
        async fn populates_the_instructions_for_oror_expressions() {
            let mut walker = default_walker();
            walker.backpatch_maps.push(HashMap::new());

            let mut node = BinaryOpNode {
                l: Box::new(ExpressionNode::from(123)),
                r: Box::new(ExpressionNode::from("sup?")),
                op: BinaryOperation::OrOr,
                span: None,
            };

            let _ = walker.visit_binary_op(&mut node).await;

            let expected = vec![
                Copy(
                    RegisterVariant::Constant(Register(0)),
                    RegisterVariant::Local(Register(1)),
                ),
                Jnz(RegisterVariant::Local(Register(1)), Address(0)),
                Copy(
                    RegisterVariant::Constant(Register(1)),
                    RegisterVariant::Local(Register(1)),
                ),
            ];

            assert_eq!(walker_init_instructions(&mut walker), expected);
        }

        #[tokio::test]
        async fn populates_the_instructions_for_function_composition() {
            let mut walker = default_walker();
            walker.backpatch_maps.push(HashMap::new());

            let mut node = BinaryOpNode {
                l: Box::new(ExpressionNode::FunctionPtr(FunctionPtrNode {
                    receiver: None,
                    arguments: None,
                    name: ustr("dump"),
                    span: None,
                })),
                r: Box::new(ExpressionNode::FunctionPtr(FunctionPtrNode {
                    receiver: None,
                    arguments: None,
                    name: ustr("this_object"),
                    span: None,
                })),
                op: BinaryOperation::Compose,
                span: None,
            };

            let _ = walker.visit_binary_op(&mut node).await;

            let expected = vec![
                FunctionPtrConst {
                    location: RegisterVariant::Local(Register(1)),
                    name: ustr("dump"),
                    receiver: FunctionReceiver::Efun,
                },
                FunctionPtrConst {
                    location: RegisterVariant::Local(Register(2)),
                    name: ustr("this_object"),
                    receiver: FunctionReceiver::Efun,
                },
                call_efun("compose", ArgList(0)),
                Copy(
                    RegisterVariant::Local(Register(0)),
                    RegisterVariant::Local(Register(3)),
                ),
            ];

            assert_eq!(walker_init_instructions(&mut walker), expected);
        }
    }

    mod test_break {
        use lpc_rs_core::register::Register;

        use super::*;

        #[tokio::test]
        async fn breaks_out_of_while_loops() {
            let code = r#"
                void create() {
                    int i;
                    while (i < 10) {
                        dump(i);
                        if (i > 5) {
                            dump("breaking");
                            break;
                        }
                        i += 1;
                    }
                }
            "#;

            let mut walker = walk_prog(code).await;
            let expected = vec![
                Jmp(Address(6)),
                call_efun("dump", ArgList(0)),
                Jncmp(
                    Comparison::Gt,
                    RegisterVariant::Local(Register(1)),
                    RegisterVariant::Constant(Register(0)),
                    Address(5),
                ),
                call_efun("dump", ArgList(1)),
                Jmp(Address(7)),
                Add(
                    RegisterVariant::Local(Register(1)),
                    RegisterVariant::Constant(Register(2)),
                    RegisterVariant::Local(Register(1)),
                ),
                Jcmp(
                    Comparison::Lt,
                    RegisterVariant::Local(Register(1)),
                    RegisterVariant::Constant(Register(3)),
                    Address(1),
                ),
                Copy(
                    RegisterVariant::Constant(Register(4)),
                    RegisterVariant::Local(Register(0)),
                ),
                Ret,
            ];

            assert_eq!(
                walker_function_instructions(&mut walker, "create"),
                expected
            );
        }

        #[tokio::test]
        async fn breaks_out_of_for_loops() {
            let code = r#"
                void create() {
                    for (int i = 0; i < 10; i += 1) {
                        dump(i);
                        if (i > 5) {
                            dump("breaking");
                            break;
                        }
                        i += 1;
                    }
                }
            "#;

            let mut walker = walk_prog(code).await;
            let expected = vec![
                Copy(
                    RegisterVariant::Constant(Register(0)),
                    RegisterVariant::Local(Register(1)),
                ),
                Jmp(Address(8)),
                call_efun("dump", ArgList(0)),
                Jncmp(
                    Comparison::Gt,
                    RegisterVariant::Local(Register(1)),
                    RegisterVariant::Constant(Register(1)),
                    Address(6),
                ),
                call_efun("dump", ArgList(1)),
                Jmp(Address(9)),
                Add(
                    RegisterVariant::Local(Register(1)),
                    RegisterVariant::Constant(Register(3)),
                    RegisterVariant::Local(Register(1)),
                ),
                Add(
                    RegisterVariant::Local(Register(1)),
                    RegisterVariant::Constant(Register(3)),
                    RegisterVariant::Local(Register(1)),
                ),
                Jcmp(
                    Comparison::Lt,
                    RegisterVariant::Local(Register(1)),
                    RegisterVariant::Constant(Register(4)),
                    Address(2),
                ),
                Copy(
                    RegisterVariant::Constant(Register(0)),
                    RegisterVariant::Local(Register(0)),
                ),
                Ret,
            ];

            assert_eq!(
                walker_function_instructions(&mut walker, "create"),
                expected
            );
        }

        #[tokio::test]
        async fn breaks_out_of_do_while_loops() {
            let code = r#"
                void create() {
                    int i;
                    do {
                        dump(i);
                        if (i > 5) {
                            dump("breaking");
                            break;
                        }
                        i += 1;
                    } while (i < 10);
                }
            "#;

            let mut walker = walk_prog(code).await;
            let expected = vec![
                call_efun("dump", ArgList(0)),
                Jncmp(
                    Comparison::Gt,
                    RegisterVariant::Local(Register(1)),
                    RegisterVariant::Constant(Register(0)),
                    Address(4),
                ),
                call_efun("dump", ArgList(1)),
                Jmp(Address(6)),
                Add(
                    RegisterVariant::Local(Register(1)),
                    RegisterVariant::Constant(Register(2)),
                    RegisterVariant::Local(Register(1)),
                ),
                Jcmp(
                    Comparison::Lt,
                    RegisterVariant::Local(Register(1)),
                    RegisterVariant::Constant(Register(3)),
                    Address(0),
                ),
                Copy(
                    RegisterVariant::Constant(Register(4)),
                    RegisterVariant::Local(Register(0)),
                ),
                Ret,
            ];

            assert_eq!(
                walker_function_instructions(&mut walker, "create"),
                expected
            );
        }

        #[tokio::test]
        async fn breaks_out_of_switch_statements() {
            let code = r#"
                void create() {
                    int i = 666;
                    switch (i) {
                    case 666:
                        dump("YEAH BABY");
                        break;
                    default:
                        dump("very");
                    case 10..200:
                        dump("weak");
                        break;
                    }
                }
            "#;

            let mut walker = walk_prog(code).await;
            let expected = vec![
                Copy(
                    RegisterVariant::Constant(Register(0)),
                    RegisterVariant::Local(Register(1)),
                ),
                Jcmp(
                    Comparison::Eq,
                    RegisterVariant::Local(Register(1)),
                    RegisterVariant::Constant(Register(0)),
                    Address(5),
                ),
                Jcmp(
                    Comparison::Lt,
                    RegisterVariant::Local(Register(1)),
                    RegisterVariant::Constant(Register(1)),
                    Address(4),
                ),
                Jcmp(
                    Comparison::Lte,
                    RegisterVariant::Local(Register(1)),
                    RegisterVariant::Constant(Register(2)),
                    Address(8),
                ),
                Jmp(Address(7)),
                call_efun("dump", ArgList(0)),
                Jmp(Address(9)),
                call_efun("dump", ArgList(1)),
                call_efun("dump", ArgList(2)),
                Copy(
                    RegisterVariant::Constant(Register(6)),
                    RegisterVariant::Local(Register(0)),
                ),
                Ret,
            ];

            assert_eq!(
                walker_function_instructions(&mut walker, "create"),
                expected
            );
        }
    }

    mod test_visit_call {
        use lpc_rs_asm::instruction::Instruction::{Call, CallOther, CatchEnd, CatchStart, Div};
        use lpc_rs_core::{function_arity::FunctionArity, function_flags::FunctionFlags};

        use super::*;
        use crate::test_support::compile_prog;

        fn get_call_node(code: &str, context: &mut CompilationContext) -> CallNode {
            let mut prog_node = lpc_parser::ProgramParser::new()
                .parse(context, LexWrapper::new(code, 0).triples())
                .unwrap();
            if let Some(AstNode::Decl(mut node)) = prog_node.body.pop()
                && let Some(VarInitNode { value, .. }) = node.initializations.pop()
                && let Some(ExpressionNode::Call(node)) = value
            {
                node
            } else {
                panic!("expected call node");
            }
        }

        #[tokio::test]
        async fn populates_the_instructions_for_local_calls() {
            let mut walker = default_walker();
            let call = "mixed m = local_function(4 - 5);";
            let mut node = get_call_node(call, &mut walker.context);

            walker.visit_call(&mut node).await.unwrap();

            let expected = vec![Call(
                ustr("local_function__v__/test/local.c__pb__"),
                ArgList(0),
            )];

            assert_eq!(walker_init_instructions(&mut walker), expected);
        }

        #[tokio::test]
        async fn populates_the_instructions_for_efuns() {
            let mut walker = default_walker();
            let call = "mixed m = dump(4 - 5);";
            let mut node = get_call_node(call, &mut walker.context);

            let _ = walker.visit_call(&mut node).await;

            let expected = vec![call_efun("dump", ArgList(0))];

            assert_eq!(walker_init_instructions(&mut walker), expected);
        }

        #[tokio::test]
        async fn populates_the_instructions_for_simul_efuns() {
            let mut walker = default_walker();
            let call = "mixed m = simul_efun(4 - 5);";
            let mut node = get_call_node(call, &mut walker.context);

            let _ = walker.visit_call(&mut node).await;

            let expected = vec![CallSimulEfun(ustr("simul_efun"), ArgList(0))];

            assert_eq!(walker_init_instructions(&mut walker), expected);
        }

        #[tokio::test]
        async fn populates_the_instructions_for_call_other() {
            let check = |code: &'static str, expected: Vec<Instruction>| async move {
                let wrapped = format!("void create() {{ {}; }}", code);
                let (prog, _, _) = compile_prog(&wrapped).await;

                // `closure-1` is the outer closure that refers to $1.
                let instructions = &find_function(&prog.functions, "create")
                    .unwrap()
                    .instructions;

                assert_eq!(instructions, &expected);
            };

            let expected = vec![
                CallOther(
                    RegisterVariant::Constant(Register(0)),
                    RegisterVariant::Constant(Register(2)),
                    ArgList(0),
                ),
                Copy(
                    RegisterVariant::Constant(Register(3)),
                    RegisterVariant::Local(Register(0)),
                ),
                Ret,
            ];
            check(r#""foo"->print(4 - 5)"#, expected).await;

            let expected = vec![
                CallOther(
                    RegisterVariant::Constant(Register(0)),
                    RegisterVariant::Constant(Register(1)),
                    ArgList(0),
                ),
                Copy(
                    RegisterVariant::Constant(Register(3)),
                    RegisterVariant::Local(Register(0)),
                ),
                Ret,
            ];
            check(r#"call_other("foo", "print", 4 - 5)"#, expected).await;
        }

        #[tokio::test]
        async fn populates_the_instructions_for_sizeof() {
            let check = |code: &'static str, expected: Vec<Instruction>| async move {
                let wrapped = format!("void create() {{ {}; }}", code);
                let (prog, _, _) = compile_prog(&wrapped).await;

                let instructions = &find_function(&prog.functions, "create")
                    .unwrap()
                    .instructions;

                assert_eq!(instructions, &expected);
            };

            let expected = vec![
                PushArrayItem(RegisterVariant::Constant(Register(0))),
                PushArrayItem(RegisterVariant::Constant(Register(1))),
                PushArrayItem(RegisterVariant::Constant(Register(2))),
                AConst(RegisterVariant::Local(Register(1))),
                Sizeof(
                    RegisterVariant::Local(Register(1)),
                    RegisterVariant::Local(Register(2)),
                ),
                Copy(
                    RegisterVariant::Constant(Register(3)),
                    RegisterVariant::Local(Register(0)),
                ),
                Ret,
            ];
            check(r#"sizeof(({ 1, 2, "c" }))"#, expected).await;
        }

        #[tokio::test]
        async fn populates_the_instructions_for_catch() {
            let call = "void create() { catch(12 / 0); }";
            let (prog, _, _) = compile_prog(call).await;
            let instructions = &find_function(&prog.functions, "create")
                .unwrap()
                .instructions;

            let expected = vec![
                CatchStart(RegisterVariant::Local(Register(1)), Address(2)),
                Div(
                    RegisterVariant::Constant(Register(0)),
                    RegisterVariant::Constant(Register(1)),
                    RegisterVariant::Local(Register(1)),
                ),
                CatchEnd,
                Copy(
                    RegisterVariant::Constant(Register(1)),
                    RegisterVariant::Local(Register(0)),
                ),
                Ret,
            ];

            assert_eq!(instructions, &expected);
        }

        #[tokio::test]
        async fn populates_the_instructions_for_function_pointers() {
            let mut context = CompilationContext::default();
            let prototype = FunctionPrototypeBuilder::default()
                .name("marfin")
                .filename(Arc::new("marfin".into()))
                .return_type(LpcType::Int(false))
                .arity(FunctionArity::new(1))
                .build()
                .unwrap();

            context
                .function_prototypes
                .insert("marfin".into(), prototype);

            context.scopes.push_new(); // push a global scope
            context.scopes.push_new(); // push a local scope
            let mut sym = Symbol::new("my_func", LpcType::Function(false));
            sym.location = Some(RegisterVariant::Local(Register(1)));
            context.scopes.current_mut().unwrap().insert(sym);

            let call = "void create() { function my_func = (: $1 :); my_func(666); }";
            let (prog, _, _) = compile_prog(call).await;
            let instructions = &find_function(&prog.functions, "create")
                .unwrap()
                .instructions;

            let expected = vec![
                FunctionPtrConst {
                    location: RegisterVariant::Local(Register(1)),
                    receiver: FunctionReceiver::Local,
                    name: ustr("closure-0__x__/my_file.c__pv__x"),
                },
                CallFp(RegisterVariant::Local(Register(1)), ArgList(0)),
                Copy(
                    RegisterVariant::Constant(Register(1)),
                    RegisterVariant::Local(Register(0)),
                ),
                Ret,
            ];

            assert_eq!(instructions, &expected);
        }

        #[tokio::test]
        async fn populates_the_instructions_for_global_function_pointers() {
            let mut context = CompilationContext::default();
            let prototype = FunctionPrototypeBuilder::default()
                .name("marfin")
                .filename(Arc::new("marfin".into()))
                .return_type(LpcType::Int(false))
                .arity(FunctionArity::new(1))
                .build()
                .unwrap();

            context
                .function_prototypes
                .insert("marfin".into(), prototype);

            context.scopes.push_new(); // push a global scope
            let mut sym = Symbol::new("my_func", LpcType::Function(false));
            sym.location = Some(RegisterVariant::Global(Register(0)));
            context.scopes.current_mut().unwrap().insert(sym);

            let call = "function my_func = (: $1 :); void create() { my_func(666); }";
            let (prog, _, _) = compile_prog(call).await;
            let instructions = &find_function(&prog.functions, "create")
                .unwrap()
                .instructions;

            let expected = vec![
                CallFp(RegisterVariant::Global(Register(0)), ArgList(0)),
                Copy(
                    RegisterVariant::Constant(Register(1)),
                    RegisterVariant::Local(Register(0)),
                ),
                Ret,
            ];

            assert_eq!(instructions, &expected);
        }

        #[tokio::test]
        async fn copies_non_void_call_results() {
            let mut context = CompilationContext::default();
            let prototype = FunctionPrototypeBuilder::default()
                .name("marfin")
                .filename(Arc::new("marfin.c".into()))
                .return_type(LpcType::Int(false))
                .arity(FunctionArity::new(1))
                .span(Some(Span::new(0, 0..0)))
                .build()
                .unwrap();

            context
                .function_prototypes
                .insert("marfin".into(), prototype);
            let mut walker = CodegenWalker::new(context);
            let call = "mixed m = marfin(666);";
            let mut node = get_call_node(call, &mut walker.context);

            let _ = walker.visit_call(&mut node).await;

            let expected = vec![
                Call(ustr("marfin__i__marfin.c__pb__"), ArgList(0)),
                Copy(
                    RegisterVariant::Local(Register(0)),
                    RegisterVariant::Local(Register(1)),
                ),
            ];

            assert_eq!(walker_init_instructions(&mut walker), expected);
        }

        #[tokio::test]
        async fn does_not_copy_void_call_results() {
            let mut context = CompilationContext::default();
            let prototype = FunctionPrototypeBuilder::default()
                .name("void_thing")
                .filename(Arc::new("void_thing.c".into()))
                .return_type(LpcType::Void)
                .arity(FunctionArity::new(1))
                .span(Some(Span::new(0, 0..0)))
                .build()
                .unwrap();

            context
                .function_prototypes
                .insert("void_thing".into(), prototype);
            let mut walker = CodegenWalker::new(context);
            let call = "mixed m = void_thing(666);";
            let mut node = get_call_node(call, &mut walker.context);

            let _ = walker.visit_call(&mut node).await;

            let expected = vec![Call(ustr("void_thing__v__void_thing.c__pb__"), ArgList(0))];

            assert_eq!(walker_init_instructions(&mut walker), expected);
        }

        #[tokio::test]
        async fn copies_non_void_efun_results() {
            let mut walker = default_walker();
            let call = r#"mixed m = clone_object("/foo.c");"#;
            let mut node = get_call_node(call, &mut walker.context);

            let _ = walker.visit_call(&mut node).await;

            let expected = vec![
                call_efun("clone_object", ArgList(0)),
                Copy(
                    RegisterVariant::Local(Register(0)),
                    RegisterVariant::Local(Register(1)),
                ),
            ];

            assert_eq!(walker_init_instructions(&mut walker), expected);
        }

        #[tokio::test]
        async fn does_not_copy_void_efun_results() {
            let mut walker = default_walker();
            let call = r#"mixed m = dump("lkajsdflkajsdf");"#;
            let mut node = get_call_node(call, &mut walker.context);

            let _ = walker.visit_call(&mut node).await;

            let expected = vec![call_efun("dump", ArgList(0))];

            assert_eq!(walker_init_instructions(&mut walker), expected);
        }

        #[tokio::test]
        async fn handles_ellipsis_functions() {
            let mut context = CompilationContext::default();
            let prototype = FunctionPrototypeBuilder::default()
                .name("my_func")
                .filename(Arc::new("my_func.c".into()))
                .return_type(LpcType::Void)
                .arity(FunctionArity::new(1))
                .arg_types(vec![LpcType::String(false)])
                .flags(FunctionFlags::default().with_ellipsis(true))
                .span(Some(Span::new(0, 0..0)))
                .build()
                .unwrap();

            context
                .function_prototypes
                .insert("my_func".into(), prototype);
            let mut walker = CodegenWalker::new(context);
            let call = "mixed m = my_func(\"hello!\", 42, \"cool beans\");";
            let mut node = get_call_node(call, &mut walker.context);

            let _ = walker.visit_call(&mut node).await;

            let expected = vec![Call(ustr("my_func__v__my_func.c__pb_e__s"), ArgList(0))];

            assert_eq!(walker_init_instructions(&mut walker), expected);
        }

        #[tokio::test]
        async fn handles_chained_calls() {
            let call = "mixed m = papplyv(dump, ({ \"foo\", 25 }))();";

            // do a stupid dance to get the efuns into the context
            let walker = default_walker();

            let mut ctx = walker.into_context();
            let mut node = get_call_node(call, &mut ctx);

            // This walk by Scope Walker will actually populate the efuns.
            let mut walker = ScopeWalker::new(ctx);
            walker.visit_call(&mut node).await.unwrap();

            let ctx = walker.into_context();
            let mut walker = CodegenWalker::new(ctx);
            walker.visit_call(&mut node).await.unwrap();

            let expected = vec![
                FunctionPtrConst {
                    location: RegisterVariant::Local(Register(1)),
                    receiver: FunctionReceiver::Efun,
                    name: ustr("dump"),
                },
                PushArrayItem(RegisterVariant::Constant(Register(0))),
                PushArrayItem(RegisterVariant::Constant(Register(1))),
                AConst(RegisterVariant::Local(Register(2))),
                call_efun("papplyv", ArgList(0)),
                Copy(
                    RegisterVariant::Local(Register(0)),
                    RegisterVariant::Local(Register(3)),
                ),
                CallFp(RegisterVariant::Local(Register(3)), ArgList(1)),
                Copy(
                    RegisterVariant::Local(Register(0)),
                    RegisterVariant::Local(Register(4)),
                ),
            ];

            assert_eq!(walker_init_instructions(&mut walker), expected);
        }
    }

    mod test_visit_block {
        use super::*;

        #[tokio::test]
        async fn test_visit_block_populates_instructions() {
            let block = "void marf() { { int a = '🏯'; dump(a); } }";
            let mut prog_node: ProgramNode = lpc_parser::ProgramParser::new()
                .parse(
                    &mut CompilationContext::default(),
                    LexWrapper::new(block, 0).triples(),
                )
                .unwrap();
            let node = if let AstNode::FunctionDef(n) = prog_node.body.first_mut().unwrap() {
                if let AstNode::Block(n) = n.body.first_mut().unwrap() {
                    n
                } else {
                    panic!("Expected a block node");
                }
            } else {
                panic!("Expected a function def node");
            };

            let mut scope_walker = ScopeWalker::default();
            scope_walker.enter_scope(&mut node.scope_id);
            let _ = scope_walker.visit_block(node).await;
            scope_walker.exit_scope();

            let context = scope_walker.into_context();
            let mut walker = CodegenWalker::new(context);
            walker.enter_scope(&mut node.scope_id);
            let _ = walker.visit_block(node).await;
            walker.exit_scope();

            let expected = vec![
                Copy(
                    RegisterVariant::Constant(Register(0)),
                    RegisterVariant::Local(Register(1)),
                ),
                call_efun("dump", ArgList(0)),
            ];

            assert_eq!(walker_init_instructions(&mut walker), expected);
        }
    }

    #[tokio::test]
    async fn test_visit_comma_expression_populates_the_instructions() {
        let mut walker = default_walker();

        let mut expr = CommaExpressionNode::new(vec![
            ExpressionNode::from(123),
            ExpressionNode::from("foo"),
            ExpressionNode::from(vec![ExpressionNode::from(666)]),
        ]);

        let _ = walker.visit_comma_expression(&mut expr).await;

        let expected = vec![
            PushArrayItem(RegisterVariant::Constant(Register(2))),
            AConst(RegisterVariant::Local(Register(1))),
        ];

        assert_eq!(walker_init_instructions(&mut walker), expected);
        assert_eq!(walker.current_result, RegisterVariant::Local(Register(1)));
    }

    mod test_visit_closure {
        use indoc::indoc;

        use super::*;

        fn get_closure_node(code: &str, context: &mut CompilationContext) -> ClosureNode {
            let mut prog_node = lpc_parser::ProgramParser::new()
                .parse(context, LexWrapper::new(code, 0).triples())
                .unwrap();
            if let Some(AstNode::Decl(mut node)) = prog_node.body.pop()
                && let Some(VarInitNode { value, .. }) = node.initializations.pop()
                && let Some(ExpressionNode::Closure(node)) = value
            {
                node
            } else {
                panic!("expected call node");
            }
        }

        async fn compile(code: &str) -> CodegenWalker {
            let mut context = CompilationContext::default();

            let mut node = get_closure_node(code, &mut context);

            let mut prototype_walker = FunctionPrototypeWalker::new(context);
            let _ = prototype_walker.visit_closure(&mut node).await;
            let mut context = prototype_walker.into_context();

            context.scopes.push_new(); // global scope

            let mut scope_walker = ScopeWalker::new(context);
            scope_walker.enter_scope(&mut node.scope_id);
            let _ = scope_walker.visit_closure(&mut node).await;
            scope_walker.exit_scope();

            let mut context = scope_walker.into_context();
            context.scopes.goto_root();

            let mut walker = CodegenWalker::new(context);
            walker.enter_scope(&mut node.scope_id);
            let _ = walker.visit_closure(&mut node).await;
            walker.exit_scope();

            walker
        }

        #[tokio::test]
        async fn populates_the_instructions() {
            let mut walker = compile("function f = (: dump(4 + 5 + $1) :);").await;

            assert_eq!(
                walker_function_instructions(&mut walker, "closure-0"),
                vec![
                    Add(
                        RegisterVariant::Constant(Register(0)),
                        RegisterVariant::Local(Register(1)),
                        RegisterVariant::Local(Register(2))
                    ),
                    call_efun("dump", ArgList(0)),
                    Ret
                ]
            );
        }

        #[tokio::test]
        async fn handles_ellipses() {
            let mut walker = compile("function f = (: [int i, ...] argv :);").await;

            assert_eq!(
                walker_function_instructions(&mut walker, "closure-0"),
                vec![
                    PopulateArgv(RegisterVariant::Local(Register(2)), 1, 1),
                    Copy(
                        RegisterVariant::Local(Register(2)),
                        RegisterVariant::Local(Register(0)),
                    ),
                    Ret,
                ]
            );
        }

        #[tokio::test]
        async fn populates_the_default_arguments() {
            let mut walker =
                compile("function f = (: [int i, int j = 666, float d = 3.54] i * j :);").await;

            assert_eq!(
                walker_function_instructions(&mut walker, "closure-0"),
                vec![
                    PopulateDefaults,
                    Jmp(Address(5)),
                    Jmp(Address(6)),
                    Mul(
                        RegisterVariant::Local(Register(1)),
                        RegisterVariant::Local(Register(2)),
                        RegisterVariant::Local(Register(0)),
                    ),
                    Ret,
                    Copy(
                        RegisterVariant::Constant(Register(0)),
                        RegisterVariant::Local(Register(2))
                    ),
                    Copy(
                        RegisterVariant::Constant(Register(1)),
                        RegisterVariant::Local(Register(3))
                    ),
                    Jmp(Address(3)),
                ],
            );
        }

        #[tokio::test]
        async fn sets_the_correct_upvalue_information() {
            let code = indoc! {r##"
                int g = 42;

                void create() {
                    int i = 666;
                    function f = (:
                        int s = 123;
                        g + i + s
                    :);
                }
            "##};
            let walker = walk_prog(code).await;

            let closure = walker
                .functions
                .values()
                .find(|f| f.name() == "closure-0")
                .expect("where's the closure?");
            assert_eq!(closure.num_upvalues, 0);
            assert_eq!(closure.local_variables.len(), 1);
            assert_eq!(&closure.local_variables.first().unwrap().name, "s");
            assert_eq!(
                &closure.local_variables.first().unwrap().location.unwrap(),
                &RegisterVariant::Local(Register(1))
            );

            let func = walker
                .functions
                .values()
                .find(|f| f.name() == "create")
                .expect("where's create()?");
            assert_eq!(func.num_upvalues, 1);
            assert_eq!(func.local_variables.len(), 2);
            assert_eq!(func.local_variables.first().unwrap().name, "i");
            assert_eq!(func.local_variables.last().unwrap().name, "f");
        }

        #[tokio::test]
        async fn a_closure_pointer_names_the_mangled_function() {
            let code = indoc! {r##"
                void create() { function f = (: 1 :); }
            "##};
            let walker = walk_prog(code).await;
            let create = walker
                .functions
                .values()
                .find(|f| f.name() == "create")
                .unwrap();
            let name_index = create
                .instructions
                .iter()
                .find_map(|i| match i {
                    Instruction::FunctionPtrConst { name, .. } => Some(*name),
                    _ => None,
                })
                .unwrap();
            let name = name_index.to_string();

            let closure = &walker.functions[&name];
            assert!(closure.is_closure());
            assert_eq!(closure.name(), "closure-0");

            let program = walker.into_program().unwrap();
            assert!(program.functions.contains_key(&ustr(&name)));
            assert!(!program.unmangled_functions.contains_key("closure-0"));
        }

        #[tokio::test]
        async fn positional_args_are_parameters_of_their_own_closure() {
            let code = indoc! {r##"
                void create() { function a = (: [int x] $3 :); function b = (: 1 :); }
            "##};
            let walker = walk_prog(code).await;

            let a = &walker.context.function_prototypes["closure-0"];
            assert_eq!(a.arity.num_args, 3);
            assert_eq!(
                a.arg_types,
                vec![
                    LpcType::Int(false),
                    LpcType::Mixed(false),
                    LpcType::Mixed(false)
                ]
            );

            let b = &walker.context.function_prototypes["closure-1"];
            assert_eq!(b.arity.num_args, 0);
        }

        #[tokio::test]
        async fn a_positional_arg_beyond_a_defaulted_parameter_is_an_error() {
            let code = indoc! {r##"
                void create() { function a = (: [int i = 5] $2 :); }
            "##};
            let walker = walk_prog(code).await;
            let errors: Vec<String> = walker
                .context
                .diagnostics
                .errors()
                .iter()
                .map(|e| e.to_string())
                .collect();
            assert!(errors.iter().any(|e| e.contains("defaulted")), "{errors:?}");
        }

        #[tokio::test]
        async fn a_captured_declaration_mints_its_cell_before_the_store() {
            let code = indoc! {r##"
                void create() { int plain = 1; int j = 1; function f = (: j :); }
            "##};
            let walker = walk_prog(code).await;
            let (create, cell) = owner_of(&walker, "j");
            let (_, plain) = owner_of(&walker, "plain");
            assert_eq!(plain, RegisterVariant::Local(Register(1)));

            let instructions = &create.instructions;
            let mint = instructions
                .iter()
                .position(|i| *i == Instruction::NewUpvalue(cell))
                .expect("the captured declaration mints its cell");
            let store = instructions
                .iter()
                .position(|i| i.dest_register() == Some(cell))
                .unwrap();
            assert!(mint < store);
            assert!(
                !instructions
                    .iter()
                    .any(|i| matches!(i, Instruction::NewUpvalue(RegisterVariant::Local(_))))
            );
        }

        /// The function owning local `var`, with that local's location.
        fn owner_of<'a>(
            walker: &'a CodegenWalker,
            var: &str,
        ) -> (&'a ProgramFunction, RegisterVariant) {
            walker
                .functions
                .values()
                .find_map(|f| {
                    let sym = f.local_variables.iter().find(|s| s.name == var)?;
                    Some((&**f, sym.location.unwrap()))
                })
                .unwrap_or_else(|| panic!("no function declares {var}"))
        }

        #[tokio::test]
        async fn a_closure_numbers_its_own_captures_after_the_creators_total() {
            let code = indoc! {r##"
                void create() {
                    function a = (: int j = 1; function x = (: j :); return x(); :);
                    int later = 5;
                    function g = (: later :);
                    function b = (: int k = 2; function y = (: k :); return y(); :);
                }
            "##};
            let walker = walk_prog(code).await;

            let (create, later) = owner_of(&walker, "later");
            assert_eq!(create.num_upvalues, 1);
            assert_eq!(later, RegisterVariant::Upvalue(Register(0)));

            let (a, j) = owner_of(&walker, "j");
            assert_eq!(a.num_upvalues, 1);
            assert_eq!(j, RegisterVariant::Upvalue(Register(1)));

            let (b, k) = owner_of(&walker, "k");
            assert_eq!(b.num_upvalues, 1);
            assert_eq!(k, RegisterVariant::Upvalue(Register(1)));
        }
    }

    mod test_continue {
        use lpc_rs_core::register::Register;

        use super::*;

        #[tokio::test]
        async fn continues_while_loops() {
            let code = r#"
                void create() {
                    int i;
                    while (i < 10) {
                        dump(i);
                        if (i > 5) {
                            dump("goin' infinite!");
                            continue;
                        }
                        i += 1;
                    }
                }
            "#;

            let mut walker = walk_prog(code).await;
            let expected = vec![
                Jmp(Address(6)),
                call_efun("dump", ArgList(0)),
                Jncmp(
                    Comparison::Gt,
                    RegisterVariant::Local(Register(1)),
                    RegisterVariant::Constant(Register(0)),
                    Address(5),
                ),
                call_efun("dump", ArgList(1)),
                Jmp(Address(6)),
                Add(
                    RegisterVariant::Local(Register(1)),
                    RegisterVariant::Constant(Register(2)),
                    RegisterVariant::Local(Register(1)),
                ),
                Jcmp(
                    Comparison::Lt,
                    RegisterVariant::Local(Register(1)),
                    RegisterVariant::Constant(Register(3)),
                    Address(1),
                ),
                Copy(
                    RegisterVariant::Constant(Register(4)),
                    RegisterVariant::Local(Register(0)),
                ),
                Ret,
            ];

            assert_eq!(
                walker_function_instructions(&mut walker, "create"),
                expected
            );
        }

        #[tokio::test]
        async fn continues_for_loops() {
            let code = r#"
                void create() {
                    for (int i = 0; i < 10; i += 1) {
                        dump(i);
                        if (i > 5) {
                            dump("goin' infinite!");
                            continue;
                        }
                        i += 1;
                    }
                }
            "#;

            let mut walker = walk_prog(code).await;
            let expected = vec![
                Copy(
                    RegisterVariant::Constant(Register(0)),
                    RegisterVariant::Local(Register(1)),
                ),
                Jmp(Address(8)),
                call_efun("dump", ArgList(0)),
                Jncmp(
                    Comparison::Gt,
                    RegisterVariant::Local(Register(1)),
                    RegisterVariant::Constant(Register(1)),
                    Address(6),
                ),
                call_efun("dump", ArgList(1)),
                Jmp(Address(7)),
                Add(
                    RegisterVariant::Local(Register(1)),
                    RegisterVariant::Constant(Register(3)),
                    RegisterVariant::Local(Register(1)),
                ),
                Add(
                    RegisterVariant::Local(Register(1)),
                    RegisterVariant::Constant(Register(3)),
                    RegisterVariant::Local(Register(1)),
                ),
                Jcmp(
                    Comparison::Lt,
                    RegisterVariant::Local(Register(1)),
                    RegisterVariant::Constant(Register(4)),
                    Address(2),
                ),
                Copy(
                    RegisterVariant::Constant(Register(0)),
                    RegisterVariant::Local(Register(0)),
                ),
                Ret,
            ];

            assert_eq!(
                walker_function_instructions(&mut walker, CREATE_FUNCTION),
                expected
            );
        }

        #[tokio::test]
        async fn continues_do_while_loops() {
            let code = r#"
                void create() {
                    int i;
                    do {
                        dump(i);
                        if (i > 5) {
                            dump("goin' infinite!");
                            continue;
                        }
                        i += 1;
                    } while (i < 10);
                }
            "#;

            let mut walker = walk_prog(code).await;
            let expected = vec![
                call_efun("dump", ArgList(0)),
                Jncmp(
                    Comparison::Gt,
                    RegisterVariant::Local(Register(1)),
                    RegisterVariant::Constant(Register(0)),
                    Address(4),
                ),
                call_efun("dump", ArgList(1)),
                Jmp(Address(5)),
                Add(
                    RegisterVariant::Local(Register(1)),
                    RegisterVariant::Constant(Register(2)),
                    RegisterVariant::Local(Register(1)),
                ),
                Jcmp(
                    Comparison::Lt,
                    RegisterVariant::Local(Register(1)),
                    RegisterVariant::Constant(Register(3)),
                    Address(0),
                ),
                Copy(
                    RegisterVariant::Constant(Register(4)),
                    RegisterVariant::Local(Register(0)),
                ),
                Ret,
            ];

            assert_eq!(
                walker_function_instructions(&mut walker, CREATE_FUNCTION),
                expected
            );
        }
    }

    #[tokio::test]
    async fn test_decl_sets_scope_and_instructions() {
        let call = "int foo = 1, *bar = ({ 56 });";
        let mut prog_node: ProgramNode = lpc_parser::ProgramParser::new()
            .parse(
                &mut CompilationContext::default(),
                LexWrapper::new(call, 0).triples(),
            )
            .unwrap();
        let node = if let AstNode::Decl(node) = prog_node.body.first_mut().unwrap() {
            node
        } else {
            panic!("Expected decl node");
        };

        let mut scope_walker = ScopeWalker::default();
        let _ = scope_walker.visit_decl(node).await;

        let context = scope_walker.into_context();
        let mut walker = CodegenWalker::new(context);
        let _ = walker.visit_decl(node).await;

        let expected = vec![
            Copy(
                RegisterVariant::Constant(Register(0)),
                RegisterVariant::Global(Register(0)),
            ),
            PushArrayItem(RegisterVariant::Constant(Register(1))),
            AConst(RegisterVariant::Local(Register(1))),
            Copy(
                RegisterVariant::Local(Register(1)),
                RegisterVariant::Global(Register(1)),
            ),
        ];

        assert_eq!(walker_init_instructions(&mut walker), expected);

        let scope = walker.context.scopes.current().unwrap();

        let foo = scope.lookup("foo").unwrap();
        assert_eq!(&foo.name, "foo");
        assert_eq!(foo.type_, LpcType::Int(false));
        assert_eq!(foo.location, Some(RegisterVariant::Global(Register(0))));
        assert_some!(foo.scope_id);
        assert_eq!(foo.span, Some(Span::new(0, 4..11)));

        let bar = scope.lookup("bar").unwrap();
        assert_eq!(&bar.name, "bar");
        assert_eq!(bar.type_, LpcType::Int(true));
        assert_eq!(bar.location, Some(RegisterVariant::Global(Register(1))));
        assert_some!(bar.scope_id);
        assert_eq!(bar.span, Some(Span::new(0, 13..25)));
    }

    mod test_visit_do_while {
        use lpc_rs_asm::instruction::Comparison;

        use super::*;
        use crate::compiler::ast::do_while_node::DoWhileNode;

        #[tokio::test]
        async fn test_populates_the_instructions() {
            let mut walker = default_walker();
            walker.backpatch_maps.push(HashMap::new());

            let mut node = DoWhileNode {
                condition: ExpressionNode::BinaryOp(BinaryOpNode {
                    l: Box::new(ExpressionNode::from(666)),
                    r: Box::new(ExpressionNode::from(777)),
                    op: BinaryOperation::EqEq,
                    span: None,
                }),
                body: Box::new(AstNode::Call(create!(
                    CallNode,
                    chain: create!(CallChain, name: ustr("dump")),
                    arguments: vec![ExpressionNode::from("body")],
                ))),
                scope_id: None,
                span: None,
            };

            let _ = walker.visit_do_while(&mut node).await;

            let expected = vec![
                call_efun("dump", ArgList(0)),
                Jcmp(
                    Comparison::Eq,
                    RegisterVariant::Constant(Register(1)),
                    RegisterVariant::Constant(Register(2)),
                    Address(0),
                ),
            ];

            assert_eq!(walker_init_instructions(&mut walker), expected);
        }
    }

    mod test_visit_for {
        use super::*;
        use crate::compiler::ast::for_node::ForNode;

        #[tokio::test]
        async fn populates_the_instructions() {
            let var = VarNode {
                name: ustr("i"),
                span: None,
                global: false,
                function_name: false,
            };

            let mut node = ForNode {
                initializer: Box::new(Some(AstNode::VarInit(VarInitNode {
                    type_: LpcType::Int(false).into(),
                    name: ustr("i"),
                    value: Some(ExpressionNode::from(10)),
                    array: false,
                    global: false,
                    span: None,
                    flags: None,
                    by_ref: false,
                }))),
                condition: Some(ExpressionNode::Var(var.clone())),
                incrementer: Some(ExpressionNode::Assignment(AssignmentNode {
                    is_compound: false,
                    lhs: Box::new(ExpressionNode::Var(var.clone())),
                    rhs: Box::new(ExpressionNode::BinaryOp(BinaryOpNode {
                        l: Box::new(ExpressionNode::Var(var.clone())),
                        r: Box::new(ExpressionNode::from(1)),
                        op: BinaryOperation::Sub,
                        span: None,
                    })),
                    span: None,
                })),
                body: Box::new(AstNode::Block(BlockNode {
                    body: vec![AstNode::Call(CallNode {
                        chain: create!(CallChain, name: ustr("dump")),
                        arguments: vec![ExpressionNode::Var(var)],
                        span: None,
                        lvalue_temps: Vec::new(),
                    })],
                    scope_id: None,
                })),
                scope_id: None,
                span: None,
            };

            let mut scope_walker = ScopeWalker::default();
            scope_walker.enter_scope(&mut node.scope_id);
            let _ = scope_walker.visit_for(&mut node).await;
            scope_walker.exit_scope();

            let context = scope_walker.into_context();
            let mut walker = CodegenWalker::new(context);
            walker.backpatch_maps.push(HashMap::new());

            walker.enter_scope(&mut node.scope_id);
            walker.visit_for(&mut node).await.unwrap();
            walker.exit_scope();

            let expected = vec![
                Copy(
                    RegisterVariant::Constant(Register(0)),
                    RegisterVariant::Local(Register(1)),
                ),
                Jmp(Address(0)),
                call_efun("dump", ArgList(0)),
                Sub(
                    RegisterVariant::Local(Register(1)),
                    RegisterVariant::Constant(Register(1)),
                    RegisterVariant::Local(Register(2)),
                ),
                Copy(
                    RegisterVariant::Local(Register(2)),
                    RegisterVariant::Local(Register(1)),
                ),
                Jnz(RegisterVariant::Local(Register(1)), Address(0)),
            ];

            assert_eq!(walker_init_instructions(&mut walker), expected);
        }
    }

    #[tokio::test]
    async fn unmangled_index_releases_spare_capacity() {
        let walker = walk_prog("void one() {} void two() {} void three() {}").await;
        let names = walker.into_program().unwrap().unmangled_functions;

        let mut untrimmed = IndexMap::<_, _, ahash::RandomState>::default();
        for (name, function) in names.iter() {
            untrimmed.insert(name.clone(), function.clone());
        }
        assert!(names.capacity() < untrimmed.capacity());
    }

    mod test_visit_function_def {
        use super::*;

        #[tokio::test]
        async fn returning_on_every_branch_does_not_warn_about_a_missing_return() {
            let programs = [
                "int main(int flag = 1) { if (flag) return 42; else return 23; }",
                "int main(int flag) { switch (flag) { case 1: return 42; default: return 23; } }",
                "int main(int flag) { if (flag) { if (flag > 1) return 42; else return 23; } else return 0; }",
            ];

            for code in programs {
                let walker = walk_prog(code).await;
                assert!(
                    walker.context.diagnostics.errors().is_empty(),
                    "{code}: {:?}",
                    walker.context.diagnostics.errors()
                );
            }
        }

        async fn assert_compiles_to(code: &str, expected: Vec<Instruction>) {
            let mut prototype_walker = FunctionPrototypeWalker::default();

            let mut prog_node: ProgramNode = lpc_parser::ProgramParser::new()
                .parse(
                    &mut CompilationContext::default(),
                    LexWrapper::new(code, 0).triples(),
                )
                .unwrap();
            let ast_node = prog_node.body.first_mut().unwrap();
            let node = if let AstNode::FunctionDef(node) = ast_node {
                node
            } else {
                panic!("Didn't receive a function def?");
            };

            let _ = prototype_walker.visit_function_def(node).await;
            let mut context = prototype_walker.into_context();

            context.scopes.push_new(); // global scope

            let mut scope_walker = ScopeWalker::new(context);
            let _ = scope_walker.visit_function_def(node).await;

            let mut context = scope_walker.into_context();
            context.scopes.goto_root();

            let mut walker = CodegenWalker::new(context);
            let _ = walker.visit_function_def(node).await;

            assert_eq!(walker_function_instructions(&mut walker, "main"), expected);
        }

        #[tokio::test]
        async fn populates_the_data() {
            assert_compiles_to(
                "int main(int i) { return i + 4; }",
                vec![
                    Add(
                        RegisterVariant::Local(Register(1)),
                        RegisterVariant::Constant(Register(0)),
                        RegisterVariant::Local(Register(0)),
                    ),
                    Ret,
                ],
            )
            .await;
        }

        #[tokio::test]
        async fn handles_ellipses() {
            assert_compiles_to(
                "int main(int i, ...) { return argv; }",
                vec![
                    PopulateArgv(RegisterVariant::Local(Register(2)), 1, 1),
                    Copy(
                        RegisterVariant::Local(Register(2)),
                        RegisterVariant::Local(Register(0)),
                    ),
                    Ret,
                ],
            )
            .await;
        }

        #[tokio::test]
        async fn populates_the_default_arguments() {
            assert_compiles_to(
                "int main(int i, int j = 666, float d = 3.54) { return i * j; }",
                vec![
                    PopulateDefaults,
                    Jmp(Address(5)),
                    Jmp(Address(6)),
                    Mul(
                        RegisterVariant::Local(Register(1)),
                        RegisterVariant::Local(Register(2)),
                        RegisterVariant::Local(Register(0)),
                    ),
                    Ret,
                    Copy(
                        RegisterVariant::Constant(Register(0)),
                        RegisterVariant::Local(Register(2)),
                    ),
                    Copy(
                        RegisterVariant::Constant(Register(1)),
                        RegisterVariant::Local(Register(3)),
                    ),
                    Jmp(Address(3)),
                ],
            )
            .await;
        }
    }

    mod test_visit_function_ptr {
        use super::*;
        use crate::compiler::ast::function_ptr_node::FunctionPtrNode;

        #[tokio::test]
        async fn populates_the_instructions_for_efuns() {
            let mut node = FunctionPtrNode {
                receiver: None,
                name: ustr("dump"),
                arguments: None,
                span: None,
            };

            let mut walker = default_walker();
            walker.visit_function_ptr(&mut node).await.unwrap();

            let expected = vec![FunctionPtrConst {
                location: RegisterVariant::Local(Register(1)),
                receiver: FunctionReceiver::Efun,
                name: ustr("dump"),
            }];

            assert_eq!(walker_init_instructions(&mut walker), expected);
        }

        #[tokio::test]
        async fn populates_the_instructions_for_simul_efuns() {
            let mut node = FunctionPtrNode {
                receiver: None,
                name: ustr("simul_efun"),
                arguments: None,
                span: None,
            };

            let mut walker = default_walker();
            walker.visit_function_ptr(&mut node).await.unwrap();

            let expected = vec![FunctionPtrConst {
                location: RegisterVariant::Local(Register(1)),
                receiver: FunctionReceiver::SimulEfun,
                name: ustr("simul_efun"),
            }];

            assert_eq!(walker_init_instructions(&mut walker), expected);
        }
    }

    mod test_visit_operator {
        use super::*;

        #[tokio::test]
        async fn stages_the_slots_in_order_before_the_closure_pointer() {
            let mut walker = walk_prog("void create() { function f = &operator(-)(, 1); }").await;
            let instructions = walker_function_instructions(&mut walker, "create");

            let hole = instructions
                .iter()
                .position(|i| matches!(i, Instruction::PushPartialArg(None)))
                .expect("the hole is staged");
            let bound = instructions
                .iter()
                .position(|i| matches!(i, Instruction::PushPartialArg(Some(_))))
                .expect("the bound argument is staged");
            let pointer = instructions
                .iter()
                .position(|i| {
                    matches!(
                        i,
                        Instruction::FunctionPtrConst {
                            receiver: FunctionReceiver::Local,
                            name,
                            ..
                        } if name.starts_with("closure-0")
                    )
                })
                .expect("the closure's pointer");
            assert!(hole < bound && bound < pointer, "{instructions:?}");
            assert!(
                walker.functions.keys().any(|k| k.starts_with("closure-0")),
                "the operator's closure is a function of the program"
            );
        }

        #[tokio::test]
        async fn the_bare_form_stages_nothing() {
            let mut walker = walk_prog("void create() { function f = operator(+); }").await;
            let instructions = walker_function_instructions(&mut walker, "create");

            assert!(
                !instructions
                    .iter()
                    .any(|i| matches!(i, Instruction::PushPartialArg(_))),
                "{instructions:?}"
            );
        }
    }

    mod test_visit_if {
        use lpc_rs_asm::instruction::{Comparison, Instruction::Jmp};

        use super::*;

        #[tokio::test]
        async fn two_returning_arms_leave_no_dead_jump() {
            let code = "int f(int x) { if (x) { return 1; } else { return 2; } }";
            let mut walker = walk_prog(code).await;

            assert_eq!(
                walker_function_instructions(&mut walker, "f"),
                vec![
                    Instruction::Jz(RegisterVariant::Local(Register(1)), Address(3)),
                    Instruction::Copy(
                        RegisterVariant::Constant(Register(0)),
                        RegisterVariant::Local(Register(0)),
                    ),
                    Instruction::Ret,
                    Instruction::Copy(
                        RegisterVariant::Constant(Register(1)),
                        RegisterVariant::Local(Register(0)),
                    ),
                    Instruction::Ret,
                ]
            );
        }

        #[tokio::test]
        async fn statements_after_a_return_are_not_emitted() {
            let code = "int f(int x) { return 1; x = 2; }";
            let mut walker = walk_prog(code).await;

            assert_eq!(
                walker_function_instructions(&mut walker, "f"),
                vec![
                    Instruction::Copy(
                        RegisterVariant::Constant(Register(0)),
                        RegisterVariant::Local(Register(0)),
                    ),
                    Instruction::Ret,
                ]
            );
        }

        #[tokio::test]
        async fn test_populates_the_instructions() {
            let mut walker = default_walker();
            walker.backpatch_maps.push(HashMap::new());

            let mut node = IfNode {
                condition: ExpressionNode::BinaryOp(BinaryOpNode {
                    l: Box::new(ExpressionNode::from(666)),
                    r: Box::new(ExpressionNode::from(777)),
                    op: BinaryOperation::EqEq,
                    span: None,
                }),
                body: Box::new(AstNode::Call(create!(
                    CallNode,
                    chain: create!(CallChain, name: ustr("dump")),
                    arguments: vec![ExpressionNode::from("true")]
                ))),
                else_clause: Box::new(Some(AstNode::Call(CallNode {
                    chain: create!(CallChain, name: ustr("dump")),
                    arguments: vec![ExpressionNode::from("false")],
                    span: None,
                    lvalue_temps: Vec::new(),
                }))),
                scope_id: None,
                span: None,
            };

            let _ = walker.visit_if(&mut node).await;

            let expected = vec![
                Jncmp(
                    Comparison::Eq,
                    RegisterVariant::Constant(Register(0)),
                    RegisterVariant::Constant(Register(1)),
                    Address(0),
                ),
                call_efun("dump", ArgList(0)),
                Jmp(Address(0)),
                call_efun("dump", ArgList(1)),
            ];

            assert_eq!(walker_init_instructions(&mut walker), expected);
        }
    }

    mod test_constant_pool {
        use lpc_rs_function_support::constant::LpcConstant;
        use lpc_rs_utils::lpc_string::LpcString;

        use super::*;

        async fn function(code: &str, name: &str) -> Arc<ProgramFunction> {
            let walker = walk_prog(code).await;
            walker
                .functions
                .values()
                .find(|f| f.name() == name)
                .unwrap_or_else(|| panic!("no function named `{name}`"))
                .clone()
        }

        fn k(i: RegisterSize) -> RegisterVariant {
            Register(i).as_constant()
        }

        fn l(i: RegisterSize) -> RegisterVariant {
            Register(i).as_local()
        }

        fn string(s: &str) -> LpcConstant {
            LpcConstant::String(Arc::new(LpcString::Static(ustr(s))))
        }

        #[tokio::test]
        async fn a_literal_costs_no_instruction() {
            let f = function("void create() { int x = 5; }", "create").await;
            assert_eq!(
                f.instructions,
                vec![Copy(k(0), l(1)), Copy(k(1), l(0)), Ret]
            );
            assert_eq!(f.constants, vec![LpcConstant::Int(5), LpcConstant::Int(0)]);
        }

        #[tokio::test]
        async fn an_operand_reads_the_constant_directly() {
            let f = function("int f(int n) { return n - 1; }", "f").await;
            assert_eq!(f.instructions, vec![Sub(l(1), k(0), l(0)), Ret]);
            assert_eq!(f.constants, vec![LpcConstant::Int(1)]);
        }

        #[tokio::test]
        async fn a_repeated_literal_interns_once() {
            let f = function("int f(int n) { return n + 5 + 5; }", "f").await;
            assert_eq!(
                f.instructions,
                vec![Add(l(1), k(0), l(2)), Add(l(2), k(0), l(0)), Ret]
            );
            assert_eq!(f.constants, vec![LpcConstant::Int(5)]);
        }

        #[tokio::test]
        async fn distinct_literals_take_pool_order() {
            let f = function("int f(int n) { return n + 5 + 6 + 5; }", "f").await;
            assert_eq!(
                f.instructions,
                vec![
                    Add(l(1), k(0), l(2)),
                    Add(l(2), k(1), l(3)),
                    Add(l(3), k(0), l(0)),
                    Ret,
                ]
            );
            assert_eq!(f.constants, vec![LpcConstant::Int(5), LpcConstant::Int(6)]);
        }

        #[tokio::test]
        async fn a_string_literal_is_built_once() {
            let f = function("string f() { return \"a\"; }", "f").await;
            assert_eq!(f.instructions, vec![Copy(k(0), l(0)), Ret]);
            assert_eq!(f.constants, vec![string("a")]);
        }

        #[tokio::test]
        async fn zero_and_negative_zero_are_distinct_floats() {
            let f = function("float f(float x) { return x + 0.0 + -0.0; }", "f").await;
            assert_eq!(
                f.constants,
                vec![
                    LpcConstant::Float(0.0.into()),
                    LpcConstant::Float((-0.0).into())
                ]
            );
        }

        #[tokio::test]
        async fn a_closure_owns_its_pool() {
            let code = "void create() { int x = 7; function f = (: 7 + $1 :); int y = 8; }";
            let closure = function(code, "closure-0").await;
            let create = function(code, "create").await;
            assert_eq!(closure.constants, vec![LpcConstant::Int(7)]);
            assert_eq!(
                create.constants,
                vec![
                    LpcConstant::Int(7),
                    LpcConstant::Int(8),
                    LpcConstant::Int(0)
                ]
            );
        }

        #[tokio::test]
        async fn an_inherited_function_keeps_its_pool() {
            let code = "inherit \"/parent\";\nint i = 123;";
            let program = walk_prog(code).await.into_program().unwrap();
            let f = program
                .functions
                .values()
                .find(|f| f.name() == "parent_method")
                .unwrap();
            assert_eq!(
                f.constants,
                vec![string("parent method!"), LpcConstant::Int(0)]
            );
            assert_eq!(
                f.instructions,
                vec![call_efun("dump", ArgList(0)), Copy(k(1), l(0)), Ret]
            );
        }

        #[tokio::test]
        async fn a_negation_pools_nothing() {
            let f = function("int f(int x) { return -x; }", "f").await;
            assert_eq!(f.instructions, vec![Negate(l(1), l(0)), Ret]);
            assert!(f.constants.is_empty(), "{:?}", f.constants);
        }

        #[tokio::test]
        async fn an_andand_value_zeroes_from_the_pool() {
            let f = function("int f(int a, int b) { return a && b; }", "f").await;
            assert_eq!(
                f.instructions,
                vec![
                    Copy(k(0), l(3)),
                    Jz(l(1), Address(3)),
                    Copy(l(2), l(3)),
                    Copy(l(3), l(0)),
                    Ret,
                ]
            );
            assert_eq!(f.constants, vec![LpcConstant::Int(0)]);
        }

        #[tokio::test]
        async fn an_open_range_end_reads_nothing_from_the_pool() {
            let code = "int f(int x) { switch (x) { case ..5: return 2; } return 0; }";
            let f = function(code, "f").await;
            assert_eq!(
                f.instructions,
                vec![
                    Jcmp(Comparison::Lte, l(1), k(0), Address(2)),
                    Jmp(Address(4)),
                    Copy(k(1), l(0)),
                    Ret,
                    Copy(k(2), l(0)),
                    Ret,
                ]
            );
            assert_eq!(
                f.constants,
                vec![
                    LpcConstant::Int(5),
                    LpcConstant::Int(2),
                    LpcConstant::Int(0)
                ]
            );
        }

        #[tokio::test]
        async fn a_call_other_name_is_pooled() {
            let f = function("void create() { this_object()->foo(); }", "create").await;
            assert!(
                f.instructions
                    .iter()
                    .any(|i| matches!(i, CallOther(_, RegisterVariant::Constant(_), _))),
                "{:?}",
                f.instructions
            );
            assert_eq!(f.constants, vec![string("foo"), LpcConstant::Int(0)]);
        }

        #[tokio::test]
        async fn an_argument_literal_is_pushed_from_the_pool() {
            let f = function("void create() { dump(5); }", "create").await;
            assert_eq!(
                f.instructions,
                vec![call_efun("dump", ArgList(0)), Copy(k(1), l(0)), Ret]
            );
        }

        #[tokio::test]
        async fn a_missing_range_end_reads_a_pooled_minus_one() {
            let f = function("int *f(int *a) { return a[1..]; }", "f").await;
            assert!(
                f.instructions
                    .iter()
                    .any(|i| matches!(i, Range(_, _, RegisterVariant::Constant(_), _))),
                "{:?}",
                f.instructions
            );
            assert_eq!(f.constants, vec![LpcConstant::Int(1), LpcConstant::Int(-1)]);
        }

        #[tokio::test]
        async fn the_listing_shows_the_pool_and_its_operands() {
            let program = walk_prog("int f() { return 5; }")
                .await
                .into_program()
                .unwrap();
            let listing = program.listing().join("\n");
            assert!(listing.contains("    k0 = 5"), "{listing}");
            assert!(listing.contains("copy k0, r0"), "{listing}");
        }

        #[tokio::test]
        async fn a_pool_holds_at_most_65536_constants() {
            let mut walker = default_walker();
            for i in 0..65536 {
                walker.constant(LpcConstant::Int(i), None).unwrap();
            }
            let err = walker.constant(LpcConstant::Int(65536), None).unwrap_err();
            assert!(err.to_string().contains("constants"), "{err}");
        }
    }

    mod test_condition_form {
        use super::*;

        async fn create_instructions(code: &str) -> Vec<Instruction> {
            let mut walker = walk_prog(code).await;
            walker_function_instructions(&mut walker, "create")
        }

        #[tokio::test]
        async fn a_negated_if_jumps_on_true() {
            let code = "void create() { int x; if (!x) { x = 1; } }";
            let expected = vec![
                Jnz(Register(1).as_local(), Address(2)),
                Copy(Register(0).as_constant(), Register(1).as_local()),
                Copy(Register(1).as_constant(), Register(0).as_local()),
                Ret,
            ];
            assert_eq!(create_instructions(code).await, expected);
        }

        #[tokio::test]
        async fn a_negated_while_loops_while_false() {
            let code = "void create() { int x; while (!x) { x = 1; } }";
            let expected = vec![
                Jmp(Address(2)),
                Copy(Register(0).as_constant(), Register(1).as_local()),
                Jz(Register(1).as_local(), Address(1)),
                Copy(Register(1).as_constant(), Register(0).as_local()),
                Ret,
            ];
            assert_eq!(create_instructions(code).await, expected);
        }

        #[tokio::test]
        async fn an_andand_if_jumps_past_on_either_false_operand() {
            let code = "void create() { int a; int b; int c; if (a && b) { c = 1; } }";
            let expected = vec![
                Jz(Register(1).as_local(), Address(3)),
                Jz(Register(2).as_local(), Address(3)),
                Copy(Register(0).as_constant(), Register(3).as_local()),
                Copy(Register(1).as_constant(), Register(0).as_local()),
                Ret,
            ];
            assert_eq!(create_instructions(code).await, expected);
        }

        #[tokio::test]
        async fn an_oror_if_enters_on_the_first_true_operand() {
            let code = "void create() { int a; int b; int c; if (a || b) { c = 1; } }";
            let expected = vec![
                Jnz(Register(1).as_local(), Address(2)),
                Jz(Register(2).as_local(), Address(3)),
                Copy(Register(0).as_constant(), Register(3).as_local()),
                Copy(Register(1).as_constant(), Register(0).as_local()),
                Ret,
            ];
            assert_eq!(create_instructions(code).await, expected);
        }

        #[tokio::test]
        async fn an_andand_do_while_loops_on_both_true_operands() {
            let code = "void create() { int a; int b; int c; do { c++; } while (a && b); }";
            let expected = vec![
                Inc(Register(3).as_local()),
                Jz(Register(1).as_local(), Address(3)),
                Jnz(Register(2).as_local(), Address(0)),
                Copy(Register(0).as_constant(), Register(0).as_local()),
                Ret,
            ];
            assert_eq!(create_instructions(code).await, expected);
        }

        #[tokio::test]
        async fn a_negated_andand_flips_both_operands() {
            let code = "void create() { int a; int b; int c; if (!(a && b)) { c = 1; } }";
            let expected = vec![
                Jz(Register(1).as_local(), Address(2)),
                Jnz(Register(2).as_local(), Address(3)),
                Copy(Register(0).as_constant(), Register(3).as_local()),
                Copy(Register(1).as_constant(), Register(0).as_local()),
                Ret,
            ];
            assert_eq!(create_instructions(code).await, expected);
        }

        #[tokio::test]
        async fn a_negated_oror_with_a_negated_operand_flips_twice() {
            let code = "void create() { int a; int b; int c; if (!(a || !b)) { c = 1; } }";
            let expected = vec![
                Jnz(Register(1).as_local(), Address(3)),
                Jz(Register(2).as_local(), Address(3)),
                Copy(Register(0).as_constant(), Register(3).as_local()),
                Copy(Register(1).as_constant(), Register(0).as_local()),
                Ret,
            ];
            assert_eq!(create_instructions(code).await, expected);
        }

        #[tokio::test]
        async fn an_andand_ternary_condition_leaves_no_value() {
            let code = "void create() { int a; int b; int c; c = (a && b) ? 1 : 2; }";
            let expected = vec![
                Jz(Register(1).as_local(), Address(4)),
                Jz(Register(2).as_local(), Address(4)),
                Copy(Register(0).as_constant(), Register(4).as_local()),
                Jmp(Address(5)),
                Copy(Register(1).as_constant(), Register(4).as_local()),
                Copy(Register(4).as_local(), Register(3).as_local()),
                Copy(Register(2).as_constant(), Register(0).as_local()),
                Ret,
            ];
            assert_eq!(create_instructions(code).await, expected);
        }

        #[tokio::test]
        async fn a_literal_true_while_has_no_test() {
            let code = "void create() { int c; while (1) { c++; if (c > 2) break; } }";
            let expected = vec![
                Inc(Register(1).as_local()),
                Jncmp(
                    Comparison::Gt,
                    Register(1).as_local(),
                    Register(0).as_constant(),
                    Address(3),
                ),
                Jmp(Address(4)),
                Jmp(Address(0)),
                Copy(Register(1).as_constant(), Register(0).as_local()),
                Ret,
            ];
            assert_eq!(create_instructions(code).await, expected);
        }

        #[tokio::test]
        async fn a_literal_false_do_while_runs_once() {
            let code = "void create() { int c; do { c++; } while (0); }";
            let expected = vec![
                Inc(Register(1).as_local()),
                Copy(Register(0).as_constant(), Register(0).as_local()),
                Ret,
            ];
            assert_eq!(create_instructions(code).await, expected);
        }

        #[tokio::test]
        async fn a_literal_false_if_emits_nothing() {
            let code = "void create() { int c; if (0) { c = 1; } }";
            let expected = vec![Copy(Register(1).as_constant(), Register(0).as_local()), Ret];
            assert_eq!(create_instructions(code).await, expected);
        }

        #[tokio::test]
        async fn an_andand_value_sends_its_left_operand_through_the_condition_form() {
            let code = "void create() { int a; int b; int c; c = (a && b) && 1; }";
            let expected = vec![
                Copy(Register(0).as_constant(), Register(4).as_local()),
                Jz(Register(1).as_local(), Address(4)),
                Jz(Register(2).as_local(), Address(4)),
                Copy(Register(1).as_constant(), Register(4).as_local()),
                Copy(Register(4).as_local(), Register(3).as_local()),
                Copy(Register(0).as_constant(), Register(0).as_local()),
                Ret,
            ];
            assert_eq!(create_instructions(code).await, expected);
        }
    }

    #[tokio::test]
    async fn test_visit_int_populates_the_instructions() {
        let mut walker = default_walker();

        let mut tree = IntNode::new(666);
        let mut tree0 = IntNode::new(0);
        let mut tree1 = IntNode::new(1);

        let _ = walker.visit_int(&mut tree).await;
        let _ = walker.visit_int(&mut tree0).await;
        let _ = walker.visit_int(&mut tree1).await;

        assert_eq!(walker.current_result, Register(2).as_constant());
        assert!(walker_init_instructions(&mut walker).is_empty());
        assert_eq!(
            walker.function_stack.last().unwrap().constants,
            vec![
                LpcConstant::Int(666),
                LpcConstant::Int(0),
                LpcConstant::Int(1)
            ]
        );
    }

    mod test_statement_bump {
        use super::*;

        #[tokio::test]
        async fn a_statement_increment_on_a_global_emits_a_bare_inc() {
            let mut walker = walk_prog("int g;\nvoid create() { g++; }").await;

            let expected = vec![
                Inc(Register(0).as_global()),
                Copy(Register(0).as_constant(), Register(0).as_local()),
                Ret,
            ];
            assert_eq!(
                walker_function_instructions(&mut walker, "create"),
                expected
            );
        }

        #[tokio::test]
        async fn a_used_post_increment_keeps_its_pre_value_copy() {
            let mut walker = walk_prog("int g;\nvoid create() { int k = g++; }").await;

            let instructions = walker_function_instructions(&mut walker, "create");
            assert!(
                instructions
                    .iter()
                    .any(|i| matches!(i, Copy(RegisterVariant::Global(_), _))),
                "the observed pre-value needs its copy: {instructions:?}"
            );
        }

        #[tokio::test]
        async fn a_global_for_increment_emits_a_bare_inc() {
            let mut walker =
                walk_prog("int g;\nvoid create() { for (g = 0; g < 2; g++) {} }").await;

            let instructions = walker_function_instructions(&mut walker, "create");
            assert!(
                instructions
                    .iter()
                    .all(|i| !matches!(i, Copy(RegisterVariant::Local(_), _))),
                "a for-increment's value is unused: {instructions:?}"
            );
            assert!(instructions.contains(&Inc(Register(0).as_global())));
        }
    }

    mod test_coalesce {
        use super::*;

        #[tokio::test]
        async fn a_global_assignment_lands_in_the_global() {
            let mut walker = walk_prog("int c;\nvoid create() { c = c + 1; }").await;

            let expected = vec![
                Add(
                    RegisterVariant::Global(Register(0)),
                    RegisterVariant::Constant(Register(0)),
                    RegisterVariant::Global(Register(0)),
                ),
                Copy(
                    RegisterVariant::Constant(Register(1)),
                    RegisterVariant::Local(Register(0)),
                ),
                Ret,
            ];
            assert_eq!(
                walker_function_instructions(&mut walker, "create"),
                expected
            );
        }

        #[tokio::test]
        async fn a_returned_expression_lands_in_r0() {
            let mut walker = walk_prog(
                "int f() { int a = 1; int b = 2; return a + b; }\nvoid create() { f(); }",
            )
            .await;

            let expected = vec![
                Copy(
                    RegisterVariant::Constant(Register(0)),
                    RegisterVariant::Local(Register(1)),
                ),
                Copy(
                    RegisterVariant::Constant(Register(1)),
                    RegisterVariant::Local(Register(2)),
                ),
                Add(
                    RegisterVariant::Local(Register(1)),
                    RegisterVariant::Local(Register(2)),
                    RegisterVariant::Local(Register(0)),
                ),
                Ret,
            ];
            assert_eq!(walker_function_instructions(&mut walker, "f"), expected);

            // The statement-position call result is dead, so its copy is too.
            let expected = vec![
                Call(ustr("f__i____pb__"), ArgList(0)),
                Copy(
                    RegisterVariant::Constant(Register(0)),
                    RegisterVariant::Local(Register(0)),
                ),
                Ret,
            ];
            assert_eq!(
                walker_function_instructions(&mut walker, "create"),
                expected
            );
        }

        #[tokio::test]
        async fn a_statement_increment_keeps_no_pre_value() {
            let mut walker = walk_prog("void create() { int i; i++; }").await;

            let expected = vec![
                Inc(Register(1).as_local()),
                Copy(Register(0).as_constant(), Register(0).as_local()),
                Ret,
            ];
            assert_eq!(
                walker_function_instructions(&mut walker, "create"),
                expected
            );
        }

        #[tokio::test]
        async fn a_second_call_result_reads_r0_where_the_first_cannot() {
            let mut walker =
                walk_prog("int f() { return 1; }\nint g() { return 2; }\nint a = f() + g();").await;

            let expected = vec![
                Call(ustr("f__i____pb__"), ArgList(0)),
                // g clobbers r0 before the add, so this copy must stay.
                Copy(Register(0).as_local(), Register(1).as_local()),
                Call(ustr("g__i____pb__"), ArgList(1)),
                Add(
                    Register(1).as_local(),
                    Register(0).as_local(),
                    Register(0).as_global(),
                ),
                Copy(Register(0).as_constant(), Register(0).as_local()),
                Ret,
            ];
            assert_eq!(
                walker_function_instructions(&mut walker, INIT_GLOBALS),
                expected
            );
        }

        #[tokio::test]
        async fn a_staged_argument_reads_r0() {
            let mut walker = walk_prog("int f() { return 1; }\nvoid create() { dump(f()); }").await;

            let expected = vec![
                Call(ustr("f__i____pb__"), ArgList(0)),
                call_efun("dump", ArgList(1)),
                Copy(
                    RegisterVariant::Constant(Register(0)),
                    RegisterVariant::Local(Register(0)),
                ),
                Ret,
            ];
            assert_eq!(
                walker_function_instructions(&mut walker, "create"),
                expected
            );
        }

        #[tokio::test]
        async fn a_void_return_call_copies_nothing() {
            let mut walker = walk_prog("void f() { }\nvoid create() { return f(); }").await;

            let expected = vec![Call(ustr("f__v____pb__"), ArgList(0)), Ret];
            assert_eq!(
                walker_function_instructions(&mut walker, "create"),
                expected
            );
        }
    }

    mod test_visit_program {
        use super::*;

        #[tokio::test]
        async fn populates_the_instructions() {
            let prog = "
                void create() {
                    1 + 3 - 5;
                    dump(4 + 5);
                }
            ";

            let walker = walk_prog(prog).await;

            let expected = vec![
                Call(ustr("init-globals__v____pv__"), ArgList(0)),
                Call(ustr("create__v____pb__"), ArgList(1)),
                Ret,
            ];

            assert_eq!(walker.initializer.unwrap().instructions, expected);

            let expected = vec![
                call_efun("dump", ArgList(0)),
                Copy(
                    RegisterVariant::Constant(Register(2)),
                    RegisterVariant::Local(Register(0)),
                ),
                Ret,
            ];

            assert_eq!(
                walker
                    .functions
                    .values()
                    .find(|f| f.name() == CREATE_FUNCTION)
                    .unwrap()
                    .instructions,
                expected
            );
        }

        #[tokio::test]
        async fn initializes_the_globals() {
            let prog = r#"
                int j = 123;
                string q = "cool";
                void marf() {
                    dump(q + j);
                }
            "#;

            let instructions = generate_init_instructions(prog).await;

            let expected = [
                Copy(
                    RegisterVariant::Constant(Register(0)),
                    RegisterVariant::Global(Register(0)),
                ),
                Copy(
                    RegisterVariant::Constant(Register(1)),
                    RegisterVariant::Global(Register(1)),
                ),
                Copy(
                    RegisterVariant::Constant(Register(2)),
                    RegisterVariant::Local(Register(0)),
                ),
                Ret,
            ];

            assert_eq!(instructions, expected);
        }

        #[tokio::test]
        async fn calls_create_if_create_is_defined() {
            let prog = r#"
                int q = 666;
                int marf() {
                    return 3;
                }
                void create() {
                    dump(marf() + " times a winner!");
                }
            "#;

            let walker = walk_prog(prog).await;

            let expected = [
                Call(ustr("init-globals__v____pv__"), ArgList(0)),
                Call(ustr("create__v____pb__"), ArgList(1)),
                Ret,
            ];

            assert_eq!(walker.initializer.unwrap().instructions, expected);
        }

        #[tokio::test]
        async fn tracks_global_registers_over_multiple_sections() {
            let prog = r#"
                int q = 666;
                int marf() {
                    return 3;
                }
                int r = 777;
            "#;

            let instructions = generate_init_instructions(prog).await;

            let expected = [
                Copy(
                    RegisterVariant::Constant(Register(0)),
                    RegisterVariant::Global(Register(0)),
                ),
                Copy(
                    RegisterVariant::Constant(Register(1)),
                    RegisterVariant::Global(Register(1)),
                ),
                Copy(
                    RegisterVariant::Constant(Register(2)),
                    RegisterVariant::Local(Register(0)),
                ),
                Ret,
            ];

            assert_eq!(instructions, expected);
        }
    }

    #[tokio::test]
    async fn visit_return_populates_the_instructions() {
        let mut walker = default_walker();

        let mut node = ReturnNode::new(Some(ExpressionNode::from(IntNode::new(666))));
        let _ = walker.visit_return(&mut node).await;

        let expected = vec![
            Copy(
                RegisterVariant::Constant(Register(0)),
                RegisterVariant::Local(Register(0)),
            ),
            Ret,
        ];

        assert_eq!(walker_init_instructions(&mut walker), expected);

        /* === */

        let mut walker = default_walker();
        let mut node = ReturnNode::new(None);
        let _ = walker.visit_return(&mut node).await;

        let expected = vec![
            Copy(
                RegisterVariant::Constant(Register(0)),
                RegisterVariant::Local(Register(0)),
            ),
            Ret,
        ];

        assert_eq!(walker_init_instructions(&mut walker), expected);
    }

    #[tokio::test]
    async fn test_visit_string_populates_the_instructions() {
        let mut walker = default_walker();
        let mut node = StringNode::new("marf");
        let mut node2 = StringNode::new("tacos");
        let mut node3 = StringNode::new("marf");

        let _ = walker.visit_string(&mut node).await;
        let _ = walker.visit_string(&mut node2).await;
        let _ = walker.visit_string(&mut node3).await;

        // The third literal is the first one again.
        assert_eq!(walker.current_result, Register(0).as_constant());
        assert!(walker_init_instructions(&mut walker).is_empty());
        let pool = &walker.function_stack.last().unwrap().constants;
        assert_eq!(pool.len(), 2);
        assert!(matches!(&pool[0], LpcConstant::String(s) if s.to_str() == "marf"));
        assert!(matches!(&pool[1], LpcConstant::String(s) if s.to_str() == "tacos"));
    }

    mod test_inverted_loops {
        use super::*;

        async fn create_instructions(code: &str) -> Vec<Instruction> {
            let mut walker = walk_prog(code).await;
            walker_function_instructions(&mut walker, "create")
        }

        #[tokio::test]
        async fn a_while_jumps_to_its_test_first() {
            let code = "void create() { int i; while (i < 3) { i++; } }";
            let expected = vec![
                Jmp(Address(2)),
                Inc(Register(1).as_local()),
                Jcmp(
                    Comparison::Lt,
                    Register(1).as_local(),
                    Register(0).as_constant(),
                    Address(1),
                ),
                Copy(Register(1).as_constant(), Register(0).as_local()),
                Ret,
            ];
            assert_eq!(create_instructions(code).await, expected);
        }

        #[tokio::test]
        async fn a_for_continues_at_its_incrementer_before_its_test() {
            let code = "void create() { int i, c; for (i = 0; i < 3; i++) { if (i == 1) continue; c++; } }";
            let expected = vec![
                Copy(Register(0).as_constant(), Register(1).as_local()),
                Jmp(Address(6)),
                Jncmp(
                    Comparison::Eq,
                    Register(1).as_local(),
                    Register(1).as_constant(),
                    Address(4),
                ),
                Jmp(Address(5)),
                Inc(Register(2).as_local()),
                Inc(Register(1).as_local()),
                Jcmp(
                    Comparison::Lt,
                    Register(1).as_local(),
                    Register(2).as_constant(),
                    Address(2),
                ),
                Copy(Register(0).as_constant(), Register(0).as_local()),
                Ret,
            ];
            assert_eq!(create_instructions(code).await, expected);
        }

        #[tokio::test]
        async fn a_for_without_a_condition_has_no_entry_jump() {
            let code = "void create() { int c; for (;;) { if (c) break; } }";
            let expected = vec![
                Jz(Register(1).as_local(), Address(2)),
                Jmp(Address(3)),
                Jmp(Address(0)),
                Copy(Register(0).as_constant(), Register(0).as_local()),
                Ret,
            ];
            assert_eq!(create_instructions(code).await, expected);
        }

        #[tokio::test]
        async fn a_literal_true_for_has_no_entry_jump() {
            let code = "void create() { int c; for (; 1;) { if (c) break; } }";
            let expected = vec![
                Jz(Register(1).as_local(), Address(2)),
                Jmp(Address(3)),
                Jmp(Address(0)),
                Copy(Register(0).as_constant(), Register(0).as_local()),
                Ret,
            ];
            assert_eq!(create_instructions(code).await, expected);
        }

        #[tokio::test]
        async fn a_literal_false_while_emits_nothing() {
            let code = "void create() { int c; while (0) { c++; } }";
            let expected = vec![Copy(Register(0).as_constant(), Register(0).as_local()), Ret];
            assert_eq!(create_instructions(code).await, expected);
        }

        #[tokio::test]
        async fn a_foreach_loads_the_element_after_its_entry_jump() {
            let code = "void create() { foreach (x : ({ 1 })) { } }";
            let expected = vec![
                PushArrayItem(Register(0).as_constant()),
                AConst(Register(3).as_local()),
                Sizeof(Register(3).as_local(), Register(4).as_local()),
                Jmp(Address(6)),
                Load(
                    Register(3).as_local(),
                    Register(2).as_local(),
                    Register(1).as_local(),
                ),
                Inc(Register(2).as_local()),
                Jncmp(
                    Comparison::Eq,
                    Register(2).as_local(),
                    Register(4).as_local(),
                    Address(4),
                ),
                Copy(Register(1).as_constant(), Register(0).as_local()),
                Ret,
            ];
            assert_eq!(create_instructions(code).await, expected);
        }

        #[tokio::test]
        async fn a_mapping_foreach_loads_the_key_then_the_value_after_its_entry_jump() {
            let code = "void create() { mapping m; foreach (k, v : m) { } }";
            let expected = vec![
                Copy(Register(1).as_local(), Register(4).as_local()),
                Sizeof(Register(4).as_local(), Register(6).as_local()),
                Jmp(Address(6)),
                LoadMappingKey(
                    Register(4).as_local(),
                    Register(5).as_local(),
                    Register(2).as_local(),
                ),
                Load(
                    Register(4).as_local(),
                    Register(2).as_local(),
                    Register(3).as_local(),
                ),
                Inc(Register(5).as_local()),
                Jncmp(
                    Comparison::Eq,
                    Register(5).as_local(),
                    Register(6).as_local(),
                    Address(3),
                ),
                Copy(Register(0).as_constant(), Register(0).as_local()),
                Ret,
            ];
            assert_eq!(create_instructions(code).await, expected);
        }
    }

    mod test_visit_switch {
        use super::*;

        #[tokio::test]
        async fn tests_come_first_then_the_bodies_in_source_order() {
            let code = r#"
                void create() {
                    switch(666) {
                        case 1:
                            dump("one");
                            break;
                        case 2:
                            dump("two");
                            break;
                        default:
                            dump("default");
                            break;
                    }
                }
            "#;
            let expected = vec![
                Jcmp(
                    Comparison::Eq,
                    RegisterVariant::Constant(Register(0)),
                    RegisterVariant::Constant(Register(1)),
                    Address(3),
                ),
                Jcmp(
                    Comparison::Eq,
                    RegisterVariant::Constant(Register(0)),
                    RegisterVariant::Constant(Register(2)),
                    Address(5),
                ),
                Jmp(Address(7)),
                call_efun("dump", ArgList(0)),
                Jmp(Address(8)),
                call_efun("dump", ArgList(1)),
                Jmp(Address(8)),
                call_efun("dump", ArgList(2)),
                Copy(
                    RegisterVariant::Constant(Register(6)),
                    RegisterVariant::Local(Register(0)),
                ),
                Ret,
            ];

            let mut walker = walk_prog(code).await;
            assert_eq!(
                walker_function_instructions(&mut walker, "create"),
                expected
            );
        }

        #[tokio::test]
        async fn a_switch_without_a_default_jumps_past_its_bodies() {
            let code = r#"void create() { switch (1) { case 1: dump("one"); } }"#;
            let expected = vec![
                Jcmp(
                    Comparison::Eq,
                    RegisterVariant::Constant(Register(0)),
                    RegisterVariant::Constant(Register(0)),
                    Address(2),
                ),
                Jmp(Address(3)),
                call_efun("dump", ArgList(0)),
                Copy(
                    RegisterVariant::Constant(Register(2)),
                    RegisterVariant::Local(Register(0)),
                ),
                Ret,
            ];

            let mut walker = walk_prog(code).await;
            assert_eq!(
                walker_function_instructions(&mut walker, "create"),
                expected
            );
        }

        #[tokio::test]
        async fn a_default_first_in_source_order_is_still_tested_last() {
            let code =
                r#"void create() { switch (1) { default: dump("d"); case 1: dump("one"); } }"#;
            let expected = vec![
                Jcmp(
                    Comparison::Eq,
                    RegisterVariant::Constant(Register(0)),
                    RegisterVariant::Constant(Register(0)),
                    Address(2),
                ),
                call_efun("dump", ArgList(0)),
                call_efun("dump", ArgList(1)),
                Copy(
                    RegisterVariant::Constant(Register(3)),
                    RegisterVariant::Local(Register(0)),
                ),
                Ret,
            ];

            let mut walker = walk_prog(code).await;
            assert_eq!(
                walker_function_instructions(&mut walker, "create"),
                expected
            );
        }

        #[tokio::test]
        async fn a_case_inside_an_if_is_collected() {
            let code = r#"
                int f(int x) {
                    switch (x) { case 1: if (0) { case 2: return 2; } return 1; default: return 0; }
                }
            "#;
            let mut walker = walk_prog(code).await;
            let expected = vec![
                Jcmp(
                    Comparison::Eq,
                    RegisterVariant::Local(Register(1)),
                    RegisterVariant::Constant(Register(0)),
                    Address(3),
                ),
                Jcmp(
                    Comparison::Eq,
                    RegisterVariant::Local(Register(1)),
                    RegisterVariant::Constant(Register(1)),
                    Address(4),
                ),
                Jmp(Address(8)),
                Jmp(Address(6)),
                Copy(
                    RegisterVariant::Constant(Register(1)),
                    RegisterVariant::Local(Register(0)),
                ),
                Ret,
                Copy(
                    RegisterVariant::Constant(Register(0)),
                    RegisterVariant::Local(Register(0)),
                ),
                Ret,
                Copy(
                    RegisterVariant::Constant(Register(2)),
                    RegisterVariant::Local(Register(0)),
                ),
                Ret,
            ];

            assert_eq!(walker_function_instructions(&mut walker, "f"), expected);
        }

        #[tokio::test]
        async fn a_nested_switch_keeps_its_own_chain() {
            let code = r#"
                int f(int x, int y) {
                    switch (x) { case 1: switch (y) { case 1: return 11; } return 1; }
                    return 0;
                }
            "#;
            let mut walker = walk_prog(code).await;
            let expected = vec![
                Jcmp(
                    Comparison::Eq,
                    RegisterVariant::Local(Register(1)),
                    RegisterVariant::Constant(Register(0)),
                    Address(2),
                ),
                Jmp(Address(8)),
                Jcmp(
                    Comparison::Eq,
                    RegisterVariant::Local(Register(2)),
                    RegisterVariant::Constant(Register(0)),
                    Address(4),
                ),
                Jmp(Address(6)),
                Copy(
                    RegisterVariant::Constant(Register(1)),
                    RegisterVariant::Local(Register(0)),
                ),
                Ret,
                Copy(
                    RegisterVariant::Constant(Register(0)),
                    RegisterVariant::Local(Register(0)),
                ),
                Ret,
                Copy(
                    RegisterVariant::Constant(Register(2)),
                    RegisterVariant::Local(Register(0)),
                ),
                Ret,
            ];

            assert_eq!(walker_function_instructions(&mut walker, "f"), expected);
        }
    }

    mod test_visit_ternary {
        use lpc_rs_asm::instruction::{Comparison, Instruction::Jmp};

        use super::*;
        use crate::compiler::ast::ternary_node::TernaryNode;

        #[tokio::test]
        async fn populates_the_instructions() {
            let mut node = TernaryNode {
                condition: Box::new(ExpressionNode::BinaryOp(BinaryOpNode {
                    l: Box::new(ExpressionNode::from(2)),
                    r: Box::new(ExpressionNode::from(3)),
                    op: BinaryOperation::Lte,
                    span: None,
                })),
                body: Box::new(ExpressionNode::from(666)),
                else_clause: Box::new(ExpressionNode::from(777)),
                span: None,
            };

            let mut walker = CodegenWalker::new(CompilationContext::default());
            walker.backpatch_maps.push(HashMap::new());

            walker.visit_ternary(&mut node).await.unwrap();

            let expected = vec![
                Jncmp(
                    Comparison::Lte,
                    RegisterVariant::Constant(Register(0)),
                    RegisterVariant::Constant(Register(1)),
                    Address(0),
                ),
                Copy(
                    RegisterVariant::Constant(Register(2)),
                    RegisterVariant::Local(Register(1)),
                ),
                Jmp(Address(0)),
                Copy(
                    RegisterVariant::Constant(Register(3)),
                    RegisterVariant::Local(Register(1)),
                ),
            ];

            assert_eq!(walker_init_instructions(&mut walker), expected);
        }
    }

    mod test_unary_op {
        use super::*;

        async fn setup(op: UnaryOperation, is_post: bool) -> CodegenWalker {
            let mut walker = default_walker();
            let mut node = UnaryOpNode {
                op,
                expr: Box::new(ExpressionNode::from(666)),
                span: None,
                is_post,
            };

            let _ = walker.visit_unary_op(&mut node).await;
            walker
        }

        /// `op` applied to a variable living in local register 9.
        async fn setup_on_var(op: UnaryOperation, is_post: bool) -> CodegenWalker {
            let mut context = CompilationContext::default();
            context.scopes.push_new();
            let mut sym = Symbol::new("x", LpcType::Int(false));
            sym.location = Some(RegisterVariant::Local(Register(9)));
            context.scopes.current_mut().unwrap().insert(sym);
            let mut walker = CodegenWalker::new(context);

            let mut node = UnaryOpNode {
                op,
                expr: Box::new(ExpressionNode::Var(VarNode {
                    name: ustr("x"),
                    span: None,
                    global: false,
                    function_name: false,
                })),
                span: None,
                is_post,
            };

            let _ = walker.visit_unary_op(&mut node).await;
            walker
        }

        mod negate {
            use super::*;

            #[tokio::test]
            async fn populates_instructions() {
                let mut walker = setup(UnaryOperation::Negate, false).await;

                let expected = vec![Negate(
                    RegisterVariant::Constant(Register(0)),
                    RegisterVariant::Local(Register(1)),
                )];

                assert_eq!(walker_init_instructions(&mut walker), expected);
            }
        }

        mod inc {
            use super::*;

            #[tokio::test]
            async fn populates_instructions_for_pre() {
                let mut walker = setup_on_var(UnaryOperation::Inc, false).await;

                let expected = vec![Inc(RegisterVariant::Local(Register(9)))];

                assert_eq!(walker_init_instructions(&mut walker), expected);
            }

            #[tokio::test]
            async fn populates_instructions_for_post() {
                let mut walker = setup_on_var(UnaryOperation::Inc, true).await;

                let expected = vec![
                    Copy(
                        RegisterVariant::Local(Register(9)),
                        RegisterVariant::Local(Register(1)),
                    ),
                    Inc(RegisterVariant::Local(Register(9))),
                ];

                assert_eq!(walker_init_instructions(&mut walker), expected);
            }
        }

        mod dec {
            use super::*;

            #[tokio::test]
            async fn populates_instructions_for_pre() {
                let mut walker = setup_on_var(UnaryOperation::Dec, false).await;

                let expected = vec![Dec(RegisterVariant::Local(Register(9)))];

                assert_eq!(walker_init_instructions(&mut walker), expected);
            }

            #[tokio::test]
            async fn populates_instructions_for_post() {
                let mut walker = setup_on_var(UnaryOperation::Dec, true).await;

                let expected = vec![
                    Copy(
                        RegisterVariant::Local(Register(9)),
                        RegisterVariant::Local(Register(1)),
                    ),
                    Dec(RegisterVariant::Local(Register(9))),
                ];

                assert_eq!(walker_init_instructions(&mut walker), expected);
            }
        }

        mod bang {
            use super::*;

            #[tokio::test]
            async fn populates_instructions() {
                let mut walker = setup(UnaryOperation::Bang, false).await;

                let expected = vec![Not(
                    RegisterVariant::Constant(Register(0)),
                    RegisterVariant::Local(Register(1)),
                )];

                assert_eq!(walker_init_instructions(&mut walker), expected);
            }
        }

        mod bitwise_not {
            use super::*;

            #[tokio::test]
            async fn populates_instructions() {
                let mut walker = setup(UnaryOperation::BitwiseNot, false).await;

                let expected = vec![BitwiseNot(
                    RegisterVariant::Constant(Register(0)),
                    RegisterVariant::Local(Register(1)),
                )];

                assert_eq!(walker_init_instructions(&mut walker), expected);
            }
        }

        mod element_step {
            use super::*;

            /// `x[1]` stepped, `x` an `int *` in local register 9.
            async fn stepped_element(op: UnaryOperation, is_post: bool) -> Vec<Instruction> {
                let mut context = CompilationContext::default();
                context.scopes.push_new();
                let mut sym = Symbol::new("x", LpcType::Int(true));
                sym.location = Some(RegisterVariant::Local(Register(9)));
                context.scopes.current_mut().unwrap().insert(sym);
                let mut walker = CodegenWalker::new(context);

                let mut node = UnaryOpNode {
                    op,
                    expr: Box::new(ExpressionNode::from(BinaryOpNode {
                        l: Box::new(ExpressionNode::Var(VarNode {
                            name: ustr("x"),
                            span: None,
                            global: false,
                            function_name: false,
                        })),
                        r: Box::new(ExpressionNode::from(1)),
                        op: BinaryOperation::Index,
                        span: None,
                    })),
                    span: None,
                    is_post,
                };

                walker.visit_unary_op(&mut node).await.unwrap();
                walker_init_instructions(&mut walker)
            }

            #[tokio::test]
            async fn a_pre_step_loads_bumps_and_stores() {
                let x = RegisterVariant::Local(Register(9));
                let one = RegisterVariant::Constant(Register(0));
                let element = RegisterVariant::Local(Register(1));

                assert_eq!(
                    stepped_element(UnaryOperation::Inc, false).await,
                    vec![Load(x, one, element), Inc(element), Store(element, x, one)]
                );
            }

            #[tokio::test]
            async fn a_post_step_keeps_the_old_value_first() {
                let x = RegisterVariant::Local(Register(9));
                let one = RegisterVariant::Constant(Register(0));
                let element = RegisterVariant::Local(Register(1));
                let before = RegisterVariant::Local(Register(2));

                assert_eq!(
                    stepped_element(UnaryOperation::Dec, true).await,
                    vec![
                        Load(x, one, element),
                        Copy(element, before),
                        Dec(element),
                        Store(element, x, one),
                    ]
                );
            }
        }
    }

    mod test_cast {
        use super::*;
        use crate::compiler::ast::cast_node::CastNode;

        #[tokio::test]
        async fn asserts_the_type_into_a_fresh_register() {
            let mut context = CompilationContext::default();
            context.scopes.push_new();
            let mut sym = Symbol::new("x", LpcType::Mixed(false));
            sym.location = Some(RegisterVariant::Local(Register(9)));
            context.scopes.current_mut().unwrap().insert(sym);
            let mut walker = CodegenWalker::new(context);

            let mut node = CastNode {
                expr: Box::new(ExpressionNode::Var(VarNode {
                    name: ustr("x"),
                    span: None,
                    global: false,
                    function_name: false,
                })),
                type_: LpcType::String(true).into(),
                span: None,
            };
            walker.visit_cast(&mut node).await.unwrap();

            let types = walker.function_stack.last().unwrap().types.clone();
            let instructions = walker_init_instructions(&mut walker);
            let Some(Instruction::Cast(source, index, dest)) = instructions.last().copied() else {
                panic!("expected a cast, got {instructions:?}");
            };
            assert_eq!(types[usize::from(index.0)], LpcType::String(true));
            assert_eq!(source, RegisterVariant::Local(Register(9)));
            assert_eq!(dest, walker.current_result);
            assert_ne!(source, dest);
        }
    }

    mod test_visit_var {
        use indoc::indoc;

        use super::*;
        use crate::test_support::compile_prog;

        #[tokio::test]
        async fn test_visit_var_loads_the_var_and_sets_the_result_for_globals() {
            let mut context = CompilationContext::default();
            context.scopes.push_new();

            let mut walker = CodegenWalker::new(context);

            insert_symbol(
                &mut walker,
                Symbol {
                    name: "marf".to_string(),
                    type_: LpcType::Int(false),
                    location: Some(RegisterVariant::Global(Register(666))),
                    ..Default::default()
                },
            );

            let mut node = VarNode {
                name: ustr("marf"),
                span: None,
                global: true,
                function_name: false,
            };

            let _ = walker.visit_var(&mut node).await;
            assert_eq!(
                walker.current_result,
                RegisterVariant::Global(Register(666))
            );

            let expected = vec![];
            assert_eq!(walker_init_instructions(&mut walker), expected);
        }

        #[tokio::test]
        async fn test_visit_var_sets_the_result_for_locals() {
            let mut context = CompilationContext::default();
            context.scopes.push_new();
            let mut walker = CodegenWalker::new(context);

            insert_symbol(
                &mut walker,
                // push a global marf to ensure we don't find it.
                Symbol {
                    name: "marf".to_string(),
                    type_: LpcType::Int(false),
                    location: Some(RegisterVariant::Local(Register(444))),
                    ..Default::default()
                },
            );
            let local_id = walker.context.scopes.push_new(); // push a local scope
            insert_symbol(
                &mut walker,
                Symbol {
                    name: "marf".to_string(),
                    type_: LpcType::Int(false),
                    location: Some(RegisterVariant::Local(Register(666))),
                    scope_id: Some(local_id),
                    ..Default::default()
                },
            );

            let mut node = VarNode::new("marf");

            let _ = walker.visit_var(&mut node).await;
            assert_eq!(walker.current_result, RegisterVariant::Local(Register(666)));

            let expected = vec![];
            assert_eq!(walker_init_instructions(&mut walker), expected);
        }

        #[tokio::test]
        async fn test_closure_positional_arguments() {
            let code = indoc! { r##"
                function maker() {
                    return (: [int i] dump("i", $1); (: i :) :);
                }

                void create() {
                    function f = maker();
                    mixed i = f(1);
                }
            "## };

            let (prog, _, _) = compile_prog(code).await;

            // `closure-1` is the outer closure that refers to $1.
            let closure = find_function(&prog.functions, "closure-1").unwrap();
            assert_eq!(closure.instructions[0], call_efun("dump", ArgList(0)));
            assert_eq!(
                closure.arg_lists[0],
                vec![
                    Arg::Value(RegisterVariant::Constant(Register(0))),
                    Arg::Value(RegisterVariant::Upvalue(Register(0))),
                ]
            );
        }
    }

    mod test_argument_lists {
        use super::*;

        fn local(i: u16) -> RegisterVariant {
            RegisterVariant::Local(Register(i))
        }

        fn constant(i: u16) -> RegisterVariant {
            RegisterVariant::Constant(Register(i))
        }

        async fn function_f(code: &str) -> Arc<ProgramFunction> {
            let walker = walk_prog(code).await;
            walker
                .functions
                .values()
                .find(|f| f.name() == "f")
                .unwrap()
                .clone()
        }

        #[tokio::test]
        async fn a_computed_argument_is_read_from_its_temp() {
            let f =
                function_f("int g(int x) { return x; } int f(int a, int b) { return g(a + b); }")
                    .await;
            assert_eq!(
                f.instructions,
                vec![
                    Instruction::Add(local(1), local(2), local(3)),
                    Instruction::Call(ustr("g__i____pb__i"), ArgList(0)),
                    Instruction::Ret,
                ]
            );
            assert_eq!(f.arg_lists, vec![vec![Arg::Value(local(3))]]);
        }

        #[tokio::test]
        async fn a_named_argument_is_read_from_its_register() {
            let f = function_f("void g(int x) {} void f(int a) { g(a); }").await;
            assert_eq!(
                f.instructions,
                vec![
                    Instruction::Call(ustr("g__v____pb__i"), ArgList(0)),
                    Instruction::Copy(constant(0), local(0)),
                    Instruction::Ret,
                ]
            );
            assert_eq!(f.arg_lists, vec![vec![Arg::Value(local(1))]]);
        }

        #[tokio::test]
        async fn a_bare_receiver_name_emits_the_same_pointer_as_the_ampersand_form() {
            let a = function_f("void f(object o) { function g = o->twice; }").await;
            let b = function_f("void f(object o) { function g = &(o)->twice(); }").await;
            assert_eq!(a.instructions, b.instructions);
        }

        #[tokio::test]
        async fn a_bare_variable_receiver_is_the_parenthesised_form() {
            let a = function_f("void f(object o) { function g = &o->twice(1); }").await;
            let b = function_f("void f(object o) { function g = &(o)->twice(1); }").await;
            assert_eq!(a.instructions, b.instructions);
        }

        #[tokio::test]
        async fn a_function_valued_variable_names_a_value_receiver() {
            let f = function_f("void f(function h) { function g = &h(, 2); }").await;
            let ptr_const = f
                .instructions
                .iter()
                .find(|i| matches!(i, Instruction::FunctionPtrConst { .. }))
                .expect("a FunctionPtrConst instruction");
            assert_eq!(
                ptr_const,
                &Instruction::FunctionPtrConst {
                    location: local(2),
                    receiver: FunctionReceiver::Value(local(1)),
                    name: ustr("h"),
                }
            );
        }

        #[tokio::test]
        async fn a_spread_argument_names_its_array() {
            let f = function_f("void g() {} void f(int a, int *xs) { g(a, xs...); }").await;
            assert!(matches!(
                f.instructions[0],
                Instruction::Call(_, ArgList(0))
            ));
            assert_eq!(
                f.arg_lists,
                vec![vec![Arg::Value(local(1)), Arg::Spread(local(2))]]
            );
        }

        #[tokio::test]
        async fn a_receiver_sizeof_is_an_ordinary_call_other() {
            let f = function_f("void f(object o, int *xs) { o->sizeof(xs...); }").await;
            assert!(
                matches!(f.instructions[0], Instruction::CallOther(..)),
                "{:?}",
                f.instructions[0]
            );
            assert_eq!(f.arg_lists[0], vec![Arg::Spread(local(2))]);
        }

        #[tokio::test]
        async fn a_chained_call_spreads_too() {
            let f = function_f("void f(function fp, int *xs) { fp()(xs...); }").await;
            assert_eq!(f.arg_lists.len(), 2);
            assert_eq!(f.arg_lists[1], vec![Arg::Spread(local(2))]);
        }

        #[tokio::test]
        async fn an_implicit_efun_lvalue_after_a_spread_is_a_value() {
            // `sscanf`'s by-reference tail starts at its third argument, so
            // `b` sits on a ref position by index alone.
            let f =
                function_f(r#"void f(mixed *pre, int a, int b) { sscanf(pre..., a, b); }"#).await;
            assert_eq!(f.arg_lists.len(), 1);
            assert_eq!(f.arg_lists[0][0], Arg::Spread(local(1)));
            assert_eq!(f.arg_lists[0][2], Arg::Value(local(3)));
        }

        #[tokio::test]
        async fn an_implicit_efun_lvalue_before_a_spread_is_still_a_ref() {
            let f = function_f(
                r#"void f(string s, int a, mixed *rest) { sscanf(s, "%d", a, rest...); }"#,
            )
            .await;
            let list = &f.arg_lists[0];
            assert!(matches!(list[2], Arg::Ref(_)), "{list:?}");
            // `a`'s promotion to a cell gives it no local slot, so `rest` is local 2, not 3.
            assert_eq!(list[3], Arg::Spread(local(2)));
        }

        #[tokio::test]
        async fn a_nested_calls_result_is_read_from_r0() {
            let f = function_f(
                "int h(int x) { return x; } int g(int x, int y) { return x + y; } int f(int x) { return g(h(x), 1); }",
            )
            .await;
            assert_eq!(
                f.instructions,
                vec![
                    Instruction::Call(ustr("h__i____pb__i"), ArgList(0)),
                    Instruction::Call(ustr("g__i____pb__i_i"), ArgList(1)),
                    Instruction::Ret,
                ]
            );
            assert_eq!(
                f.arg_lists,
                vec![
                    vec![Arg::Value(local(1))],
                    vec![Arg::Value(local(0)), Arg::Value(constant(0))],
                ]
            );
        }

        #[tokio::test]
        async fn every_call_site_owns_a_list() {
            let f = function_f("void g() {} void f() { g(); g(); }").await;
            assert_eq!(
                f.instructions,
                vec![
                    Instruction::Call(ustr("g__v____pb__"), ArgList(0)),
                    Instruction::Call(ustr("g__v____pb__"), ArgList(1)),
                    Instruction::Copy(constant(0), local(0)),
                    Instruction::Ret,
                ]
            );
            assert_eq!(f.arg_lists, vec![vec![], vec![]]);
        }

        #[tokio::test]
        async fn an_efun_call_lists_its_arguments() {
            let f = function_f("void f(int a) { dump(a); }").await;
            assert_eq!(
                f.instructions,
                vec![
                    call_efun("dump", ArgList(0)),
                    Instruction::Copy(constant(0), local(0)),
                    Instruction::Ret,
                ]
            );
            assert_eq!(f.arg_lists, vec![vec![Arg::Value(local(1))]]);
        }
    }

    mod test_fused_branch {
        use super::*;

        fn local(i: u16) -> RegisterVariant {
            RegisterVariant::Local(Register(i))
        }

        fn constant(i: u16) -> RegisterVariant {
            RegisterVariant::Constant(Register(i))
        }

        async fn instructions_of_f(code: &str) -> Vec<Instruction> {
            let mut walker = walk_prog(code).await;
            walker_function_instructions(&mut walker, "f")
        }

        #[tokio::test]
        async fn an_if_comparison_is_one_branch() {
            for (operator, kind) in [
                ("<", Comparison::Lt),
                ("<=", Comparison::Lte),
                (">", Comparison::Gt),
                (">=", Comparison::Gte),
                ("==", Comparison::Eq),
                ("!=", Comparison::Ne),
            ] {
                let code = format!("void f(int a, int b) {{ if (a {operator} b) {{ a = 1; }} }}");
                assert_eq!(
                    instructions_of_f(&code).await,
                    vec![
                        Instruction::Jncmp(kind, local(1), local(2), Address(2)),
                        Instruction::Copy(constant(0), local(1)),
                        Instruction::Copy(constant(1), local(0)),
                        Instruction::Ret,
                    ],
                    "{operator}",
                );
            }
        }

        #[tokio::test]
        async fn a_negated_comparison_flips_the_polarity() {
            let code = "void f(int a, int b) { if (!(a == b)) { a = 1; } }";
            assert_eq!(
                instructions_of_f(code).await,
                vec![
                    Instruction::Jcmp(Comparison::Eq, local(1), local(2), Address(2)),
                    Instruction::Copy(constant(0), local(1)),
                    Instruction::Copy(constant(1), local(0)),
                    Instruction::Ret,
                ]
            );
        }

        #[tokio::test]
        async fn a_loop_test_jumps_back_when_it_holds() {
            let code = "int f() { int i, s; for (i = 0; i < 10; i++) { s += i; } return s; }";
            assert_eq!(
                instructions_of_f(code).await,
                vec![
                    Instruction::Copy(constant(0), local(1)),
                    Instruction::Jmp(Address(4)),
                    Instruction::Add(local(2), local(1), local(2)),
                    Instruction::Inc(local(1)),
                    Instruction::Jcmp(Comparison::Lt, local(1), constant(1), Address(2)),
                    Instruction::Copy(local(2), local(0)),
                    Instruction::Ret,
                ]
            );
        }

        #[tokio::test]
        async fn a_switch_case_is_one_branch() {
            let code = "int f(int x) { switch (x) { case 1: return 10; case 2: return 20; default: return 0; } }";
            assert_eq!(
                instructions_of_f(code).await,
                vec![
                    Instruction::Jcmp(Comparison::Eq, local(1), constant(0), Address(3)),
                    Instruction::Jcmp(Comparison::Eq, local(1), constant(1), Address(5)),
                    Instruction::Jmp(Address(7)),
                    Instruction::Copy(constant(2), local(0)),
                    Instruction::Ret,
                    Instruction::Copy(constant(3), local(0)),
                    Instruction::Ret,
                    Instruction::Copy(constant(4), local(0)),
                    Instruction::Ret,
                ]
            );
        }

        #[tokio::test]
        async fn a_range_case_misses_below_and_hits_up_to_its_end() {
            let code = "int f(int x) { switch (x) { case 1..3: return 1; default: return 0; } }";
            assert_eq!(
                instructions_of_f(code).await,
                vec![
                    Instruction::Jcmp(Comparison::Lt, local(1), constant(0), Address(2)),
                    Instruction::Jcmp(Comparison::Lte, local(1), constant(1), Address(3)),
                    Instruction::Jmp(Address(5)),
                    Instruction::Copy(constant(0), local(0)),
                    Instruction::Ret,
                    Instruction::Copy(constant(2), local(0)),
                    Instruction::Ret,
                ]
            );
        }

        #[tokio::test]
        async fn a_foreach_test_is_one_branch() {
            let code = "int f(int *a) { int s; foreach (x : a) { s += x; } return s; }";
            assert_eq!(
                instructions_of_f(code).await,
                vec![
                    Instruction::Copy(local(1), local(4)),
                    Instruction::Sizeof(local(4), local(6)),
                    Instruction::Jmp(Address(6)),
                    Instruction::Load(local(4), local(5), local(3)),
                    Instruction::Add(local(2), local(3), local(2)),
                    Instruction::Inc(local(5)),
                    Instruction::Jncmp(Comparison::Eq, local(5), local(6), Address(3)),
                    Instruction::Copy(local(2), local(0)),
                    Instruction::Ret,
                ]
            );
        }
    }

    mod test_register_packing {
        use super::*;

        #[tokio::test]
        async fn temps_that_never_meet_share_a_slot() {
            let code = r#"
                void create() {
                    int a = 1;
                    int b = 2;
                    dump(a + b);
                    dump(a - b);
                }
            "#;
            let mut walker = walk_prog(code).await;

            let expected = vec![
                Instruction::Copy(
                    RegisterVariant::Constant(Register(0)),
                    RegisterVariant::Local(Register(1)),
                ),
                Instruction::Copy(
                    RegisterVariant::Constant(Register(1)),
                    RegisterVariant::Local(Register(2)),
                ),
                Instruction::Add(
                    RegisterVariant::Local(Register(1)),
                    RegisterVariant::Local(Register(2)),
                    RegisterVariant::Local(Register(3)),
                ),
                call_efun("dump", ArgList(0)),
                Instruction::Sub(
                    RegisterVariant::Local(Register(1)),
                    RegisterVariant::Local(Register(2)),
                    RegisterVariant::Local(Register(3)),
                ),
                call_efun("dump", ArgList(1)),
                Instruction::Copy(
                    RegisterVariant::Constant(Register(2)),
                    RegisterVariant::Local(Register(0)),
                ),
                Instruction::Ret,
            ];

            assert_eq!(
                walker_function_instructions(&mut walker, "create"),
                expected
            );
            assert_eq!(
                walker
                    .functions
                    .values()
                    .find(|f| f.name() == "create")
                    .unwrap()
                    .num_locals,
                3
            );
        }

        #[tokio::test]
        async fn a_named_local_sits_below_the_temps() {
            let code = r#"
                int f(int n) {
                    dump(n + 1);
                    int x = n + 2;
                    return x;
                }
            "#;
            let mut walker = walk_prog(code).await;

            let expected = vec![
                Instruction::Add(
                    RegisterVariant::Local(Register(1)),
                    RegisterVariant::Constant(Register(0)),
                    RegisterVariant::Local(Register(3)),
                ),
                call_efun("dump", ArgList(0)),
                Instruction::Add(
                    RegisterVariant::Local(Register(1)),
                    RegisterVariant::Constant(Register(1)),
                    RegisterVariant::Local(Register(2)),
                ),
                Instruction::Copy(
                    RegisterVariant::Local(Register(2)),
                    RegisterVariant::Local(Register(0)),
                ),
                Instruction::Ret,
            ];

            assert_eq!(walker_function_instructions(&mut walker, "f"), expected);
            assert_eq!(
                walker
                    .functions
                    .values()
                    .find(|f| f.name() == "f")
                    .unwrap()
                    .num_locals,
                2
            );
        }
    }

    mod test_visit_var_init {
        use lpc_rs_asm::instruction::Instruction::MapConst;

        use super::*;

        #[tokio::test]
        async fn a_declaration_inside_a_loop_body_is_zeroed_each_time_it_runs() {
            let code = r#"
                void create() {
                    int i;
                    for (i = 0; i < 2; i++) {
                        int x;
                        x++;
                    }
                }
            "#;
            let mut walker = walk_prog(code).await;

            let expected = vec![
                Instruction::Copy(
                    RegisterVariant::Constant(Register(0)),
                    RegisterVariant::Local(Register(1)),
                ),
                Instruction::Jmp(Address(5)),
                Instruction::Copy(
                    RegisterVariant::Constant(Register(0)),
                    RegisterVariant::Local(Register(2)),
                ),
                Instruction::Inc(RegisterVariant::Local(Register(2))),
                Instruction::Inc(RegisterVariant::Local(Register(1))),
                Instruction::Jcmp(
                    Comparison::Lt,
                    RegisterVariant::Local(Register(1)),
                    RegisterVariant::Constant(Register(1)),
                    Address(2),
                ),
                Instruction::Copy(
                    RegisterVariant::Constant(Register(0)),
                    RegisterVariant::Local(Register(0)),
                ),
                Instruction::Ret,
            ];

            assert_eq!(
                walker_function_instructions(&mut walker, "create"),
                expected
            );
        }

        #[tokio::test]
        async fn a_declaration_that_runs_once_per_call_emits_nothing() {
            let code = r#"
                int create() {
                    int x;
                    if (1) {
                        int y;
                        y = x;
                    }
                    return x;
                }
            "#;
            let mut walker = walk_prog(code).await;

            let instructions = walker_function_instructions(&mut walker, "create");
            assert!(
                !instructions
                    .iter()
                    .any(|i| matches!(i, Instruction::Copy(RegisterVariant::Constant(_), _))),
                "{instructions:?}"
            );
        }

        fn setup() -> CodegenWalker {
            let mut context = CompilationContext::default();
            context.scopes.push_new();
            context.scopes.push_new();
            CodegenWalker::new(context)
        }

        async fn setup_var(type_: LpcType, walker: &mut CodegenWalker) {
            let scope_id = walker.context.scopes.current().unwrap().id;

            let sym = Symbol {
                location: Some(Register(1).as_local()),
                scope_id,
                ..Symbol::new("marf", type_)
            };
            walker.register_counter.next(); // force-increment to mimic the scope walker
            insert_symbol(walker, sym);

            let mut node = VarInitNode {
                type_: type_.into(),
                name: ustr("muffins"),
                value: Some(ExpressionNode::Var(VarNode::new("marf"))),
                array: false,
                global: false,
                span: None,
                flags: None,
                by_ref: false,
            };

            let mut new_sym = Symbol::try_from(&mut node.clone()).unwrap();
            new_sym.scope_id = scope_id;
            insert_symbol(walker, new_sym);

            let _ = walker.visit_var_init(&mut node).await;
        }

        async fn setup_literal(type_: LpcType, value: ExpressionNode, walker: &mut CodegenWalker) {
            let mut node = VarInitNode {
                type_: type_.into(),
                name: ustr("muffins"),
                value: Some(value),
                array: false,
                global: false,
                span: None,
                flags: None,
                by_ref: false,
            };

            insert_symbol(walker, Symbol::try_from(&mut node).unwrap());

            let _ = walker.visit_var_init(&mut node).await;
        }

        #[tokio::test]
        async fn test_does_not_copy_mapping_literals() {
            let mut walker = setup();
            let pairs = vec![(ExpressionNode::from("foo"), ExpressionNode::from("bar"))];
            setup_literal(
                LpcType::Mapping(false),
                ExpressionNode::Mapping(MappingNode::new(pairs, None)),
                &mut walker,
            )
            .await;

            assert_eq!(
                walker_init_instructions(&mut walker),
                [
                    PushArrayItem(RegisterVariant::Constant(Register(0))),
                    PushArrayItem(RegisterVariant::Constant(Register(1))),
                    MapConst(RegisterVariant::Local(Register(1))),
                ]
            );
        }

        #[tokio::test]
        async fn test_copies_mapping_vars() {
            let mut walker = setup();
            setup_var(LpcType::Mapping(false), &mut walker).await;

            assert_eq!(
                walker_init_instructions(&mut walker),
                [Copy(
                    RegisterVariant::Local(Register(1)),
                    RegisterVariant::Local(Register(2))
                )]
            );
        }

        #[tokio::test]
        async fn copies_int_literals_from_the_pool() {
            let mut walker = setup();
            setup_literal(
                LpcType::Int(false),
                ExpressionNode::Int(IntNode::new(123)),
                &mut walker,
            )
            .await;

            assert_eq!(
                walker_init_instructions(&mut walker),
                [Copy(
                    RegisterVariant::Constant(Register(0)),
                    RegisterVariant::Local(Register(1))
                )]
            );
        }

        #[tokio::test]
        async fn test_copies_int_vars() {
            let mut walker = setup();
            setup_var(LpcType::Int(false), &mut walker).await;

            assert_eq!(
                walker_init_instructions(&mut walker),
                [Copy(
                    RegisterVariant::Local(Register(1)),
                    RegisterVariant::Local(Register(2))
                )]
            );
        }

        #[tokio::test]
        async fn copies_float_literals_from_the_pool() {
            let mut walker = setup();
            setup_literal(
                LpcType::Float(false),
                ExpressionNode::Float(FloatNode::new(123.0)),
                &mut walker,
            )
            .await;

            assert_eq!(
                walker_init_instructions(&mut walker),
                [Copy(
                    RegisterVariant::Constant(Register(0)),
                    RegisterVariant::Local(Register(1))
                )]
            );
        }

        #[tokio::test]
        async fn test_copies_float_vars() {
            let mut walker = setup();
            setup_var(LpcType::Float(false), &mut walker).await;

            assert_eq!(
                walker_init_instructions(&mut walker),
                [Copy(
                    RegisterVariant::Local(Register(1)),
                    RegisterVariant::Local(Register(2))
                )]
            );
        }

        #[tokio::test]
        async fn copies_string_literals_from_the_pool() {
            let mut walker = setup();
            setup_literal(
                LpcType::Int(true),
                ExpressionNode::String(StringNode::new("foo")),
                &mut walker,
            )
            .await;

            assert_eq!(
                walker_init_instructions(&mut walker),
                [Copy(
                    RegisterVariant::Constant(Register(0)),
                    RegisterVariant::Local(Register(1))
                )]
            );
        }

        #[tokio::test]
        async fn test_copies_string_vars() {
            let mut walker = setup();
            setup_var(LpcType::String(false), &mut walker).await;

            assert_eq!(
                walker_init_instructions(&mut walker),
                [Copy(
                    RegisterVariant::Local(Register(1)),
                    RegisterVariant::Local(Register(2))
                )]
            );
        }

        #[tokio::test]
        async fn test_does_not_copy_array_literals() {
            let mut walker = setup();
            setup_literal(
                LpcType::Int(true),
                ExpressionNode::Array(ArrayNode::new(vec![ExpressionNode::from(1234)])),
                &mut walker,
            )
            .await;

            assert_eq!(
                walker_init_instructions(&mut walker),
                [
                    PushArrayItem(RegisterVariant::Constant(Register(0))),
                    AConst(RegisterVariant::Local(Register(1))),
                ]
            );
        }

        #[tokio::test]
        async fn test_copies_array_vars() {
            let mut walker = setup();
            setup_var(LpcType::Int(true), &mut walker).await;

            assert_eq!(
                walker_init_instructions(&mut walker),
                [Copy(
                    RegisterVariant::Local(Register(1)),
                    RegisterVariant::Local(Register(2))
                )]
            );
        }

        #[tokio::test]
        async fn copies_calls() {
            let mut walker = setup();

            let mut node = VarInitNode {
                type_: LpcType::Object(false).into(),
                name: ustr("muffins"),
                value: Some(ExpressionNode::Call(CallNode {
                    chain: create!(CallChain, name: ustr("clone_object")),
                    arguments: vec![ExpressionNode::from("/foo/bar.c")],
                    span: None,
                    lvalue_temps: Vec::new(),
                })),
                array: false,
                global: false,
                span: None,
                flags: None,
                by_ref: false,
            };

            insert_symbol(&mut walker, Symbol::try_from(&mut node.clone()).unwrap());

            let _ = walker.visit_var_init(&mut node).await;

            assert_eq!(
                walker_init_instructions(&mut walker),
                [
                    call_efun("clone_object", ArgList(0)),
                    Copy(
                        RegisterVariant::Local(Register(0)),
                        RegisterVariant::Local(Register(1))
                    ),
                ]
            );
        }

        #[tokio::test]
        async fn sets_up_globals() {
            let mut context = CompilationContext::default();
            context.scopes.push_new();
            let mut walker = CodegenWalker::new(context);

            let mut node = VarInitNode {
                type_: LpcType::Mixed(true).into(),
                name: ustr("arr"),
                value: Some(ExpressionNode::from(vec![
                    ExpressionNode::from(12),
                    ExpressionNode::from(4.3),
                    ExpressionNode::from("hello"),
                    ExpressionNode::from(vec![
                        ExpressionNode::from(1),
                        ExpressionNode::from(2),
                        ExpressionNode::from(3),
                    ]),
                ])),
                array: false,
                global: true,
                span: None,
                flags: None,
                by_ref: false,
            };

            insert_symbol(&mut walker, Symbol::try_from(&mut node.clone()).unwrap());

            let mut node2 = VarInitNode {
                type_: LpcType::Mixed(true).into(),
                name: ustr("str"),
                value: Some(ExpressionNode::from("sup")),
                array: false,
                global: true,
                span: None,
                flags: None,
                by_ref: false,
            };

            insert_symbol(&mut walker, Symbol::try_from(&mut node.clone()).unwrap());
            insert_symbol(&mut walker, Symbol::try_from(&mut node2.clone()).unwrap());

            let _ = walker.visit_var_init(&mut node).await;
            let _ = walker.visit_var_init(&mut node2).await;

            let expected = vec![
                PushArrayItem(RegisterVariant::Constant(Register(3))),
                PushArrayItem(RegisterVariant::Constant(Register(4))),
                PushArrayItem(RegisterVariant::Constant(Register(5))),
                AConst(RegisterVariant::Local(Register(1))),
                PushArrayItem(RegisterVariant::Constant(Register(0))),
                PushArrayItem(RegisterVariant::Constant(Register(1))),
                PushArrayItem(RegisterVariant::Constant(Register(2))),
                PushArrayItem(RegisterVariant::Local(Register(1))),
                AConst(RegisterVariant::Local(Register(2))),
                Copy(
                    RegisterVariant::Local(Register(2)),
                    RegisterVariant::Global(Register(0)),
                ),
                Copy(
                    RegisterVariant::Constant(Register(6)),
                    RegisterVariant::Global(Register(1)),
                ),
            ];

            assert_eq!(walker_init_instructions(&mut walker), expected);
            assert_eq!(walker.global_counter.number_emitted(), 2);
        }

        #[tokio::test]
        async fn copies_an_upvalued_var_into_its_cell() {
            let mut context = CompilationContext::default();
            context.scopes.push_new(); // push a global scope
            context.scopes.push_new(); // push a local scope
            let mut walker = CodegenWalker::new(context);

            let existing_name = "existing";

            let mut node = create!(
                VarInitNode,
                name: ustr("a"),
                value: Some(ExpressionNode::from(create!(VarNode, name: ustr(existing_name)))),
            );

            let mut sym = Symbol::try_from(&mut node.clone()).unwrap();
            sym.upvalue = true;
            sym.location = Some(RegisterVariant::Upvalue(Register(3)));

            let symbol_factory = SymbolFactory::new();
            let mut existing = symbol_factory.build(|sym| sym.name = existing_name.to_string());
            existing.location = Some(RegisterVariant::Local(Register(1)));

            insert_symbol(&mut walker, existing);
            insert_symbol(&mut walker, sym);

            walker.visit_var_init(&mut node).await.unwrap();

            assert_eq!(
                walker_init_instructions(&mut walker).last(),
                Some(&Instruction::Copy(
                    RegisterVariant::Local(Register(1)),
                    RegisterVariant::Upvalue(Register(3))
                ))
            );
            let sym = walker.context.lookup_var("a").unwrap();
            assert_eq!(sym.location.unwrap(), RegisterVariant::Upvalue(Register(3)));
        }

        #[tokio::test]
        async fn copies_an_upvalued_value_into_its_cell() {
            let mut context = CompilationContext::default();
            context.scopes.push_new(); // push a global scope
            context.scopes.push_new(); // push a local scope
            let mut walker = CodegenWalker::new(context);

            let mut node = create!(
                VarInitNode,
                name: ustr("a"),
                value: Some(ExpressionNode::from(666))
            );

            let mut sym = Symbol::try_from(&mut node.clone()).unwrap();
            sym.upvalue = true;
            sym.location = Some(RegisterVariant::Upvalue(Register(3)));

            insert_symbol(&mut walker, sym);

            walker.visit_var_init(&mut node).await.unwrap();

            assert!(matches!(
                walker_init_instructions(&mut walker).last(),
                Some(Instruction::Copy(_, RegisterVariant::Upvalue(Register(3))))
            ));
        }
    }

    mod test_visit_while {
        use lpc_rs_asm::instruction::{Comparison, Instruction::Jmp};

        use super::*;

        #[tokio::test]
        async fn test_populates_the_instructions() {
            let mut walker = default_walker();
            walker.backpatch_maps.push(HashMap::new());

            let mut node = WhileNode {
                condition: ExpressionNode::BinaryOp(BinaryOpNode {
                    l: Box::new(ExpressionNode::from(666)),
                    r: Box::new(ExpressionNode::from(777)),
                    op: BinaryOperation::EqEq,
                    span: None,
                }),
                body: Box::new(AstNode::Call(CallNode {
                    chain: create!(CallChain, name: ustr("dump")),
                    arguments: vec![ExpressionNode::from("body")],
                    span: None,
                    lvalue_temps: Vec::new(),
                })),
                scope_id: None,
                span: None,
            };

            let _ = walker.visit_while(&mut node).await;

            let expected = vec![
                Jmp(Address(0)),
                call_efun("dump", ArgList(0)),
                Jcmp(
                    Comparison::Eq,
                    RegisterVariant::Constant(Register(1)),
                    RegisterVariant::Constant(Register(2)),
                    Address(0),
                ),
            ];

            assert_eq!(walker_init_instructions(&mut walker), expected);
        }
    }

    mod test_into_program {
        use super::*;

        #[tokio::test]
        async fn sets_num_globals() {
            let code = r##"
                int i = 123, j;
                mixed *arr = ({ "foo", "bar", "baz", ({ "quux", 0 }) });
                string asdf = "asdf";
                string b;
            "##;

            let program = walk_prog(code)
                .await
                .into_program()
                .expect("failed to compile");
            assert_eq!(program.num_globals, 5)
        }

        #[tokio::test]
        async fn sizes_the_global_initializer() {
            let code = r##"
                int i = 123, j;
                mixed *arr = ({ "foo", "bar", "baz", ({ "quux", 0 }) });
                string asdf = "asdf";
                string b;
            "##;

            let program = walk_prog(code)
                .await
                .into_program()
                .expect("failed to compile");
            let init_globals = program
                .functions
                .values()
                .find(|f| f.name() == INIT_GLOBALS)
                .unwrap();
            assert_eq!(init_globals.num_locals, 1)
        }

        #[tokio::test]
        async fn sets_strings_on_functions() {
            let code = r##"
                int create() {
                    dump("sup dawg");
                    int b = 123;
                    return b;
                }
            "##;

            let program = walk_prog(code)
                .await
                .into_program()
                .expect("failed to compile");
            let create = program
                .functions
                .values()
                .find(|f| f.name() == CREATE_FUNCTION)
                .unwrap();
            assert!(create.constants.iter().any(|c| matches!(
                c,
                lpc_rs_function_support::constant::LpcConstant::String(s) if s.to_str() == "sup dawg"
            )));
        }
    }

    #[tokio::test]
    async fn sibling_parents_bind_their_original_global_operands() {
        let code = r##"
            inherit "/sibling_a";
            inherit "/sibling_b";
            int own = 5;
        "##;
        let program = walk_prog(code).await.into_program().unwrap();

        // sibling_a declares 4 globals, so sibling_b's first global follows them.
        assert_eq!(
            program.global_variables["sb"].location,
            Some(RegisterVariant::Global(Register(4)))
        );
        assert_eq!(
            program.global_variables["own"].location,
            Some(RegisterVariant::Global(Register(8)))
        );

        let b_init = &program.functions[&ustr("init-globals__v__/sibling_b.c__pv__")];
        let globals_written: Vec<_> = b_init
            .instructions
            .iter()
            .filter_map(|i| match i.dest_register() {
                Some(RegisterVariant::Global(r)) => Some(r.index()),
                _ => None,
            })
            .collect();
        assert_eq!(globals_written, vec![0, 1, 2]);

        let own_init = &program.functions[&ustr("init-globals__v____pv__")];
        assert!(own_init.instructions.iter().all(|i| !matches!(i, Call(..))));

        assert_eq!(
            program.initializer.unwrap().instructions,
            vec![
                Call(ustr("init-globals__v__/sibling_a.c__pv__"), ArgList(0)),
                Call(ustr("init-globals__v__/sibling_b.c__pv__"), ArgList(1)),
                Call(ustr("init-globals__v____pv__"), ArgList(2)),
                Call(ustr("create__v__/sibling_b.c__pb__"), ArgList(3)),
                Ret
            ]
        );
    }

    #[tokio::test]
    async fn a_program_reached_through_two_parents_has_one_block() {
        let code = r##"
            inherit "/diamond_left";
            inherit "/diamond_right";
            int own = 5;
        "##;
        let program = walk_prog(code).await.into_program().unwrap();

        // grandparent's 3 slots are shared, so `own` follows them directly.
        assert_eq!(program.num_globals, 4);
        assert_eq!(
            program.global_variables["own"].location,
            Some(RegisterVariant::Global(Register(3)))
        );
        let blocks: Vec<_> = program
            .layout
            .iter()
            .map(|r| (r.filename.to_string(), r.base, r.count))
            .collect();
        assert_eq!(
            blocks,
            [
                ("/grandparent.c".to_string(), 0, 3),
                ("/diamond_left.c".to_string(), 3, 0),
                ("/diamond_right.c".to_string(), 3, 0),
                (program.filename.to_string(), 3, 1),
            ]
        );

        let set_left_a = &program.functions[&ustr("set_left_a__v__/diamond_left.c__pb__i")];
        assert!(
            set_left_a
                .instructions
                .iter()
                .any(|i| { i.dest_register() == Some(RegisterVariant::Global(Register(0))) })
        );

        assert_eq!(
            program.initializer.unwrap().instructions,
            vec![
                Call(ustr("init-globals__v__/grandparent.c__pv__"), ArgList(0)),
                Call(ustr("init-globals__v__/diamond_left.c__pv__"), ArgList(1)),
                Call(ustr("init-globals__v__/diamond_right.c__pv__"), ArgList(2)),
                Call(ustr("init-globals__v____pv__"), ArgList(3)),
                Call(ustr("create__v__/grandparent.c__pb__"), ArgList(4)),
                Ret
            ]
        );
    }

    #[tokio::test]
    async fn tracks_inherited_globals_for_init() {
        let code = r##"
            inherit "/parent";
            int i = 123, j;
            string asdf = "asdf";
            string b;
        "##;

        let program = walk_prog(code)
            .await
            .into_program()
            .expect("failed to compile");
        let init_globals = program
            .functions
            .values()
            .find(|f| f.name() == INIT_GLOBALS)
            .unwrap();

        assert_eq!(program.num_globals, 9);
        // Only this program's own initializers; the parent's run in their own frame.
        assert_eq!(init_globals.num_locals, 0);
    }

    fn insert_symbol(walker: &mut CodegenWalker, symbol: Symbol) {
        walker
            .context
            .scopes
            .current_mut()
            .expect("No current scope to insert the symbol into.")
            .insert(symbol)
    }

    mod references {
        // `Instruction::*` is already in scope via `super::*` (outer `mod tests`).
        use super::*;

        #[tokio::test]
        async fn a_ref_argument_lists_its_cell() {
            let walker =
                walk_prog("void inc(int ref x) { x++; } void f() { int y = 1; inc(ref y); }").await;
            let f = walker.functions.values().find(|f| f.name() == "f").unwrap();
            assert_eq!(
                f.arg_lists,
                vec![vec![Arg::Ref(RegisterVariant::Upvalue(Register(0)))]]
            );
            assert!(
                f.instructions
                    .contains(&NewUpvalue(RegisterVariant::Upvalue(Register(0))))
            );
        }

        #[tokio::test]
        async fn a_ref_of_a_global_lists_the_global() {
            let walker =
                walk_prog("int g; void inc(int ref x) { x++; } void f() { inc(ref g); }").await;
            let f = walker.functions.values().find(|f| f.name() == "f").unwrap();
            assert_eq!(
                f.arg_lists,
                vec![vec![Arg::Ref(RegisterVariant::Global(Register(0)))]]
            );
        }

        #[tokio::test]
        async fn a_ref_parameter_gets_no_fresh_cell() {
            let mut walker = walk_prog("void inc(int ref x) { x++; }").await;
            let instructions = walker_function_instructions(&mut walker, "inc");
            assert!(
                !instructions.iter().any(|i| matches!(i, NewUpvalue(_))),
                "{instructions:?}"
            );
            let inc = walker
                .functions
                .values()
                .find(|f| f.name() == "inc")
                .unwrap();
            assert_eq!(
                inc.arg_locations,
                vec![RegisterVariant::Upvalue(Register(0))]
            );
            assert_eq!(inc.num_upvalues, 1);
        }

        #[tokio::test]
        async fn an_implicit_efun_lvalue_lists_its_cell() {
            let walker = walk_prog(r#"void f() { int n; sscanf("1", "%d", n); }"#).await;
            let f = walker.functions.values().find(|f| f.name() == "f").unwrap();
            assert!(
                matches!(
                    f.arg_lists[0][..],
                    [
                        Arg::Value(_),
                        Arg::Value(_),
                        Arg::Ref(RegisterVariant::Upvalue(_))
                    ]
                ),
                "{:?}",
                f.arg_lists
            );
        }
    }

    #[tokio::test]
    async fn local_initializers_keep_independent_storage() {
        use crate::interpreter::lpc_ref::LpcRef;
        use lpc_rs_core::null_mode::NullMode;
        use lpc_rs_utils::config::ConfigBuilder;

        for code in [
            "int create() { int original = 1; int copied = ++original; copied++; return original * 10 + copied; }",
            "int create() { int original = 3; int copied = --original; copied++; return original * 10 + copied; }",
            "int create() { int original = 1; int copied = (original = 2); copied++; return original * 10 + copied; }",
            "int create() { int original = 1; int copied = (0, ++original); copied++; return original * 10 + copied; }",
            "int original = 1; int create() { int copied = ++original; copied++; return original * 10 + copied; }",
            "int create() { int original = 1; function read = (: original :); int copied = ++original; copied++; return evaluate(read) * 10 + copied; }",
            "int pack(int ref original) { int copied = ++original; copied++; return original * 10 + copied; } int create() { int original = 1; return pack(ref original); }",
        ] {
            for mode in [NullMode::Zero, NullMode::Distinct] {
                let config = crate::test_config_builder!()
                    .null_mode(mode)
                    .build()
                    .unwrap();
                let task = crate::test_support::run_prog_with_config(code, Arc::new(config)).await;
                assert_eq!(task.result(), Some(LpcRef::from(23)), "{mode:?}: {code}");
            }
        }
    }

    #[tokio::test]
    async fn calls_capture_values_before_later_arguments_reassign_them() {
        use crate::interpreter::lpc_ref::LpcRef;
        use lpc_rs_core::null_mode::NullMode;
        use lpc_rs_utils::config::ConfigBuilder;

        for (code, expected) in [
            (
                "int pack(int left, int right) { return left * 10 + right; } int create() { int value = 1; return pack(value, value = 2); }",
                12,
            ),
            (
                "int value = 1; int change() { value = 2; return value; } int pack(int left, int right) { return left * 10 + right; } int create() { return pack(value, change()); }",
                12,
            ),
            (
                "int change(int ref value) { value = 2; return value; } int pack(int left, int right) { return left * 10 + right; } int create() { int value = 1; return pack(value, change(ref value)); }",
                12,
            ),
            (
                "int pack(int left, int right) { return left * 10 + right; } int create() { int value = 1; function f = pack; return f(value, value = 2); }",
                12,
            ),
            (
                "int pack(int left, int right) { return left * 10 + right; } function get_pack() { return pack; } int create() { int value = 1; return get_pack()(value, value = 2); }",
                12,
            ),
            (
                "int pack(int left, int right) { return left * 10 + right; } int create() { int *values = ({ 1 }); return pack(values..., sizeof(values = ({ 2, 3 }))); }",
                12,
            ),
            (
                "int pack(int left, int right) { return left * 10 + right; } int create() { int *values = ({ 1 }); return pack(values..., values[0] = 2); }",
                22,
            ),
            (
                "int mark(object ignored) { return 7; } int create() { object target = this_object(); return target->mark(target = nil); }",
                7,
            ),
            (
                "int mark(object ignored) { return 7; } int create() { object target = this_object(); return call_other(target, \"mark\", target = nil); }",
                7,
            ),
            (
                "int first(int ignored) { return 1; } int second(int ignored) { return 2; } int change(function ref f) { f = second; return 0; } int create() { function f = first; return f(change(ref f)); }",
                1,
            ),
        ] {
            for mode in [NullMode::Zero, NullMode::Distinct] {
                let config = crate::test_config_builder!()
                    .null_mode(mode)
                    .build()
                    .unwrap();
                let task = crate::test_support::run_prog_with_config(code, Arc::new(config)).await;
                assert_eq!(
                    task.result(),
                    Some(LpcRef::from(expected)),
                    "{mode:?}: {code}"
                );
            }
        }
    }

    mod operand_capture_regressions {
        use super::*;
        use crate::interpreter::lpc_ref::LpcRef;
        use lpc_rs_core::null_mode::NullMode;
        use lpc_rs_utils::config::ConfigBuilder;

        async fn run(code: &str, mode: NullMode) -> Option<LpcRef> {
            let config = crate::test_config_builder!()
                .null_mode(mode)
                .build()
                .unwrap();
            crate::test_support::run_prog_with_config(code, Arc::new(config))
                .await
                .result()
        }

        #[tokio::test]
        async fn arithmetic_keeps_the_left_value_before_the_right_reassigns_it() {
            let code = "int create() { int value = 1; return value + (value = 2); }";
            for mode in [NullMode::Zero, NullMode::Distinct] {
                assert_eq!(run(code, mode).await, Some(LpcRef::from(3)), "{mode:?}");
            }
        }

        #[tokio::test]
        async fn fused_comparisons_keep_the_left_value_before_the_right_reassigns_it() {
            let code =
                "int create() { int value = 1; if (value < (value = 2)) return 1; return 0; }";
            for mode in [NullMode::Zero, NullMode::Distinct] {
                assert_eq!(run(code, mode).await, Some(LpcRef::from(1)), "{mode:?}");
            }
        }

        #[tokio::test]
        async fn array_items_keep_values_before_later_items_reassign_them() {
            let code = "int create() { int value = 1; int *items = ({ value, value = 2 }); return items[0] * 10 + items[1]; }";
            for mode in [NullMode::Zero, NullMode::Distinct] {
                assert_eq!(run(code, mode).await, Some(LpcRef::from(12)), "{mode:?}");
            }
        }

        #[tokio::test]
        async fn mapping_keys_and_values_are_saved_before_later_entries_run() {
            let code = "int create() { int value = 1; mapping items = ([ value : value, value = 2 : 3 ]); return items[1] * 10 + items[2]; }";
            for mode in [NullMode::Zero, NullMode::Distinct] {
                assert_eq!(run(code, mode).await, Some(LpcRef::from(13)), "{mode:?}");
            }
        }

        #[tokio::test]
        async fn indexed_assignment_keeps_the_rhs_before_the_index_reassigns_it() {
            let code = "int create() { int value = 1; int *items = ({ 0, 0, 0 }); items[value = 2] = value; return items[2]; }";
            for mode in [NullMode::Zero, NullMode::Distinct] {
                assert_eq!(run(code, mode).await, Some(LpcRef::from(1)), "{mode:?}");
            }
        }

        #[tokio::test]
        async fn partial_arguments_keep_values_before_later_arguments_reassign_them() {
            let code = "int pack(int left, int right) { return left * 10 + right; } int create() { int value = 1; function f = &pack(value, value = 2); return evaluate(f); }";
            for mode in [NullMode::Zero, NullMode::Distinct] {
                assert_eq!(run(code, mode).await, Some(LpcRef::from(12)), "{mode:?}");
            }
        }

        #[tokio::test]
        async fn operator_arguments_keep_values_before_later_arguments_reassign_them() {
            let code = "int create() { int value = 1; function f = &operator(-)(value, value = 2); return evaluate(f); }";
            for mode in [NullMode::Zero, NullMode::Distinct] {
                assert_eq!(run(code, mode).await, Some(LpcRef::from(-1)), "{mode:?}");
            }
        }

        #[tokio::test]
        async fn partial_arguments_keep_values_before_the_receiver_runs() {
            let code = "int value = 1; object target() { value = 2; return this_object(); } int read(int x) { return x; } int create() { function f = &(target())->read(value); return evaluate(f); }";
            for mode in [NullMode::Zero, NullMode::Distinct] {
                assert_eq!(run(code, mode).await, Some(LpcRef::from(1)), "{mode:?}");
            }
        }
        #[tokio::test]
        async fn function_pointer_effects_do_not_replace_an_earlier_argument() {
            for code in [
                "int read(int number) { return number; } int take(int first, function unused) { return first; } int create() { int value = 1; return take(value, &read(value = 2)); }",
                "int value = 1; object target() { value = 2; return this_object(); } int read() { return 0; } int take(int first, function unused) { return first; } int create() { return take(value, &(target())->read()); }",
            ] {
                for mode in [NullMode::Zero, NullMode::Distinct] {
                    assert_eq!(
                        run(code, mode).await,
                        Some(LpcRef::from(1)),
                        "{mode:?}: {code}"
                    );
                }
            }
        }
    }

    #[tokio::test]
    async fn inconsistent_debug_spans_prevent_program_publication() {
        for initializer in [false, true] {
            let mut walker = walk_prog("void f() {}").await;
            let function = if initializer {
                walker.initializer.as_mut().unwrap()
            } else {
                walker
                    .functions
                    .values_mut()
                    .find(|f| f.name() == "f")
                    .unwrap()
            };
            Arc::make_mut(function).debug_spans.clear();

            let error = walker.into_program().unwrap_err();

            assert!(error.to_string().contains("out of sync"), "{error}");
        }
    }

    #[tokio::test]
    async fn pure_later_arguments_do_not_copy_an_earlier_parameter() {
        use lpc_rs_asm::instruction::Arg;

        for expression in [
            "value",
            "1",
            "1.5",
            "\"text\"",
            "nil",
            "-value",
            "!value",
            "~value",
            "value + 1",
            "(int)value",
            "({ value })",
            "({ ({ value })... })",
            "&dump()",
            "&dump(value)",
            "&target->dump()",
        ] {
            let code = format!(
                "int consume(mixed first, mixed second) {{ return 0; }} int f(int value, object target) {{ return consume(value, {expression}); }}"
            );
            let walker = walk_prog(&code).await;
            let function = walker.functions.values().find(|f| f.name() == "f").unwrap();

            assert_eq!(
                function.arg_lists.last().unwrap().first(),
                Some(&Arg::Value(Register(1).as_local())),
                "{expression}: {:?}",
                function.instructions,
            );
        }
    }

    #[tokio::test]
    async fn slice_bounds_are_copied_only_before_later_mutation() {
        let walker =
            walk_prog("mixed f(mixed *items, int begin, int end) { return items[begin..end]; }")
                .await;
        let function = walker.functions.values().find(|f| f.name() == "f").unwrap();
        let operands = function
            .instructions
            .iter()
            .find_map(|instruction| match *instruction {
                Instruction::Range(reference, begin, end, _) => Some((reference, begin, end)),
                _ => None,
            })
            .unwrap();
        assert_eq!(
            operands,
            (
                Register(1).as_local(),
                Register(2).as_local(),
                Register(3).as_local()
            ),
            "{:?}",
            function.instructions
        );

        let walker = walk_prog("string f(int end) { return \"abc\"[1..end++]; }").await;
        let function = walker.functions.values().find(|f| f.name() == "f").unwrap();
        let (reference, begin) = function
            .instructions
            .iter()
            .find_map(|instruction| match *instruction {
                Instruction::Range(reference, begin, _, _) => Some((reference, begin)),
                _ => None,
            })
            .unwrap();
        assert!(
            matches!(reference, RegisterVariant::Constant(_)),
            "{:?}",
            function.instructions
        );
        assert!(
            matches!(begin, RegisterVariant::Constant(_)),
            "{:?}",
            function.instructions
        );
    }

    #[tokio::test]
    async fn context_accessors_preserve_declarations_through_the_handoff() {
        let mut walker = walk_prog("int first() { return 1; } int retained() { return 2; }").await;

        assert!(walker.context().function_prototypes.contains_key("first"));
        assert!(
            walker
                .context_mut()
                .function_prototypes
                .remove("first")
                .is_some()
        );

        let context = walker.into_context();
        assert!(!context.function_prototypes.contains_key("first"));
        assert!(context.function_prototypes.contains_key("retained"));
    }

    #[tokio::test]
    async fn the_last_bound_argument_is_not_copied_without_a_later_effect() {
        for expression in ["&pack(value, value = 2)", "&operator(-)(value, value = 2)"] {
            let walker = walk_prog(&format!(
                "int pack(int first, int second) {{ return first * 10 + second; }} function f(int value) {{ return {expression}; }}"
            )).await;
            let function = walker.functions.values().find(|f| f.name() == "f").unwrap();
            let arguments = function
                .instructions
                .iter()
                .filter_map(|instruction| match instruction {
                    Instruction::PushPartialArg(Some(register)) => Some(*register),
                    _ => None,
                })
                .collect::<Vec<_>>();

            assert_eq!(
                arguments.len(),
                2,
                "{expression}: {:?}",
                function.instructions
            );
            assert_ne!(
                arguments[0],
                Register(1).as_local(),
                "{expression}: {:?}",
                function.instructions
            );
            assert_eq!(
                arguments[1],
                Register(1).as_local(),
                "{expression}: {:?}",
                function.instructions
            );
        }
    }

    #[tokio::test]
    async fn the_last_array_item_is_not_copied_without_a_later_effect() {
        let walker = walk_prog("mixed f(int value) { return ({ value, value = 2 }); }").await;
        let function = walker.functions.values().find(|f| f.name() == "f").unwrap();
        let items = function
            .instructions
            .iter()
            .filter_map(|instruction| match instruction {
                Instruction::PushArrayItem(register) => Some(*register),
                _ => None,
            })
            .collect::<Vec<_>>();

        assert_eq!(items.len(), 2, "{:?}", function.instructions);
        assert_ne!(
            items[0],
            Register(1).as_local(),
            "{:?}",
            function.instructions
        );
        assert_eq!(
            items[1],
            Register(1).as_local(),
            "{:?}",
            function.instructions
        );
    }

    #[tokio::test]
    async fn the_last_call_argument_is_not_copied_without_a_later_effect() {
        use lpc_rs_asm::instruction::Arg;

        for expression in [
            "pack(value, value = 2)",
            "callback(value, value = 2)",
            "get_pack()(value, value = 2)",
        ] {
            let walker = walk_prog(&format!(
                "int pack(int first, int second) {{ return first * 10 + second; }} function get_pack() {{ return pack; }} mixed f(int value, function callback) {{ return {expression}; }}"
            )).await;
            let function = walker.functions.values().find(|f| f.name() == "f").unwrap();
            let arguments = function.arg_lists.last().unwrap();

            assert_eq!(
                arguments.len(),
                2,
                "{expression}: {:?}",
                function.instructions
            );
            assert_ne!(
                arguments[0],
                Arg::Value(Register(1).as_local()),
                "{expression}: {:?}",
                function.instructions
            );
            assert_eq!(
                arguments[1],
                Arg::Value(Register(1).as_local()),
                "{expression}: {:?}",
                function.instructions
            );
        }
    }

    #[tokio::test]
    async fn the_last_mapping_entry_is_not_copied_without_a_later_effect() {
        let walker = walk_prog(
            "mixed f(int value, int other) { return ([ value : other, value = 2 : other ]); }",
        )
        .await;
        let function = walker.functions.values().find(|f| f.name() == "f").unwrap();
        let items = function
            .instructions
            .iter()
            .filter_map(|instruction| match instruction {
                Instruction::PushArrayItem(register) => Some(*register),
                _ => None,
            })
            .collect::<Vec<_>>();

        assert_eq!(items.len(), 4, "{:?}", function.instructions);
        assert_ne!(
            items[0],
            Register(1).as_local(),
            "{:?}",
            function.instructions
        );
        assert_eq!(
            items[2],
            Register(1).as_local(),
            "{:?}",
            function.instructions
        );
        assert_eq!(
            items[3],
            Register(2).as_local(),
            "{:?}",
            function.instructions
        );
    }

    #[tokio::test]
    async fn a_reference_cannot_be_returned_as_an_ordinary_value() {
        let mut walker = default_walker();
        let before = walker_init_instructions(&mut walker);
        let mut node = ReturnNode::new(Some(ExpressionNode::Ref(RefNode {
            name: ustr("value"),
            span: None,
            global: false,
        })));

        let error = walker.visit_return(&mut node).await.unwrap_err();

        assert!(
            error.to_string().contains("outside an argument list"),
            "{error}"
        );
        assert_eq!(walker_init_instructions(&mut walker), before);
    }
}
