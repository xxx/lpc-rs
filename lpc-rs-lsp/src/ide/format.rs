use super::syntax::{parse, parser, visit};
use lsp_types::{FormattingOptions, Position, Range, TextEdit};

pub fn format(text: &str, options: &FormattingOptions, selection: Option<Range>) -> Vec<TextEdit> {
    let tree = parse(&mut parser(), text);
    if tree.root_node().has_error() {
        return vec![];
    }
    let lines: Vec<_> = text.lines().collect();
    let mut depth = vec![0i32; lines.len() + 2];
    let mut protected = vec![false; depth.len()];
    visit(tree.root_node(), |node| {
        let start = node.start_position().row;
        let end = node.end_position().row;
        if start == end {
            return;
        }
        match node.kind() {
            "block" | "class_definition" | "struct_member_list" | "switch_statement"
            | "array_literal" | "mapping_literal" | "argument_list" | "parameter_list"
            | "inline_closure" | "partial_arguments" => {
                depth[start + 1] += 1;
                if lines
                    .get(end)
                    .is_some_and(|line| line.trim_start().starts_with(['}', ']', ')', ':']))
                {
                    depth[end] -= 1;
                } else {
                    depth[end + 1] -= 1;
                }
            }
            "if_statement" | "while_statement" | "for_statement" | "foreach_statement"
            | "do_statement" => {
                for field in ["body", "consequence", "alternative"] {
                    if let Some(body) = node.child_by_field_name(field)
                        && body.kind() != "block"
                        && body.start_position().row > start
                        && !body.prev_sibling().is_some_and(|prev| {
                            prev.end_position().row == body.start_position().row
                        })
                    {
                        depth[body.start_position().row] += 1;
                        depth[body.end_position().row + 1] -= 1;
                    }
                }
            }
            "switch_case" => {
                depth[start + 1] += 1;
                depth[end + 1] -= 1;
            }
            "comment" | "string_literal" | "bytes_literal" | "preproc_arg" | "char_literal" => {
                protected[start + 1..=end].fill(true);
            }
            _ => {}
        }
    });
    let mut edits = Vec::new();
    let mut level = 0i32;
    let unit = if options.insert_spaces {
        " ".repeat(options.tab_size.clamp(1, 16) as usize)
    } else {
        "\t".to_owned()
    };
    for (i, line) in lines.into_iter().enumerate() {
        level += depth[i];
        let row = i as u32;
        if protected[i]
            || selection.is_some_and(|r| {
                row < r.start.line || row > r.end.line || row == r.end.line && r.end.character == 0
            })
        {
            continue;
        }
        let body = line.trim_start_matches([' ', '\t']);
        if body.is_empty() || body.starts_with('#') {
            continue;
        }
        let prefix = &line[..line.len() - body.len()];
        let expected = unit.repeat(level.clamp(0, 128) as usize);
        if prefix != expected {
            edits.push(TextEdit::new(
                Range::new(
                    Position::new(row, 0),
                    Position::new(row, prefix.len() as u32),
                ),
                expected,
            ));
        }
    }
    edits
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn reindents_unbraced_bodies_and_limits_edits_to_selected_lines() {
        let src = "void f() {\nif (1)\nwrite(1);\n}
";
        let opts = FormattingOptions {
            tab_size: 2,
            insert_spaces: true,
            ..Default::default()
        };
        let edits = format(
            src,
            &opts,
            Some(Range::new(Position::new(2, 0), Position::new(3, 0))),
        );
        assert_eq!(edits.len(), 1);
        assert_eq!(edits[0].new_text, "    ");
    }

    #[test]
    fn preserves_multiline_strings_and_preprocessor_continuations() {
        let text = "#define X 1 + \\\n  2\nvoid f() {\nwrite(\"line\n  next\");\n}\n";
        let options = FormattingOptions {
            tab_size: 4,
            insert_spaces: true,
            ..Default::default()
        };
        let edits = format(text, &options, None);
        assert_eq!(
            edits,
            [TextEdit::new(
                Range::new(Position::new(3, 0), Position::new(3, 0)),
                "    ".into()
            )]
        );
        assert!(format("void f() {\nfoo(\n", &options, None).is_empty());
    }
}
