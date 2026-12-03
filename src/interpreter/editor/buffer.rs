use std::{fmt::Write, ops::Range, sync::Arc};

use regex::{Regex, RegexBuilder};

pub(super) const MAX_BYTES: usize = 1024 * 1024;
const MAX_LINES: usize = 16_384;
const MAX_INPUT: usize = 8_192;
const MAX_MATCH_WORK: usize = 8 * MAX_BYTES;
const HELP: &str = "Addresses: line number, . (current), $ (last), %, or first,last.\n\
    a append, i insert, c change, p print, n number, d delete.\n\
    /pattern/ or ?pattern? search, s/pattern/text/[g] substitute.\n\
    f filename, w [path] save, wq [path] or x save and quit, q quit, Q discard.\n";

type AddressRange = (usize, usize);

#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) struct Buffer {
    lines: Vec<Arc<str>>,
    cursor: usize,
    insertion: Option<usize>,
    final_newline: bool,
    pub dirty: bool,
}

pub(super) enum Action<'a> {
    Output(String),
    Filename,
    Quit,
    Save { path: &'a str, quit: bool },
}

impl Buffer {
    pub fn new(text: &str) -> Result<Self, &'static str> {
        let lines = text
            .split_terminator('\n')
            .take(MAX_LINES + 1)
            .map(Arc::from)
            .collect::<Vec<_>>();
        let buffer = Self {
            cursor: lines.len(),
            lines,
            insertion: None,
            final_newline: text.ends_with('\n'),
            dirty: false,
        };
        buffer.check_size()?;
        Ok(buffer)
    }

    pub fn input_line(&self) -> Option<usize> {
        self.insertion.map(|index| index + 1)
    }

    pub fn text(&self) -> String {
        let mut output = self.lines.join("\n");
        if self.final_newline && !self.lines.is_empty() {
            output.push('\n');
        }
        output
    }

    pub fn command<'a>(&mut self, input: &'a str) -> Result<Action<'a>, String> {
        if input.len() > MAX_INPUT || input.contains('\n') {
            return Err("Editor input must be one line of at most 8192 bytes.".into());
        }
        if let Some(index) = self.insertion {
            if input == "." {
                self.insertion = None;
            } else {
                if index == self.lines.len() {
                    self.final_newline = true;
                }
                self.lines.insert(index, Arc::from(input));
                self.cursor = index + 1;
                self.insertion = Some(index + 1);
                self.dirty = true;
                self.check_size()?;
            }
            return Ok(Action::Output(String::new()));
        }

        let (address, command) = self.addresses(input.trim_start())?;
        if address.is_some_and(|(start, end)| start > end || end > self.lines.len()) {
            return Err("Line address is out of range.".into());
        }
        match command.trim() {
            "a" => self.insert_after(address.map_or(self.cursor, |(_, end)| end)),
            "i" => self.insert_after(
                address
                    .map_or(self.cursor, |(start, _)| start)
                    .saturating_sub(1),
            ),
            "c" | "d" => {
                let range = self.line_range(address)?;
                let start = range.start;
                self.delete(range);
                if command.trim() == "c" {
                    return self.insert_after(start);
                }
                Ok(Action::Output(String::new()))
            }
            "" | "p" | "n" => {
                let command = command.trim();
                let next = self.cursor.saturating_add(1);
                let address = address.or_else(|| (command.is_empty()).then_some((next, next)));
                let range = self.line_range(address)?;
                Ok(Action::Output(self.print(range, command == "n")))
            }
            "q" if address.is_none() && self.dirty => {
                Err("Buffer has unsaved changes. Use Q to discard.".into())
            }
            "q" | "Q" if address.is_none() => Ok(Action::Quit),
            "f" if address.is_none() => Ok(Action::Filename),
            "h" if address.is_none() => Ok(Action::Output(HELP.into())),
            cmd if address.is_none() && (cmd.starts_with('/') || cmd.starts_with('?')) => {
                self.search(cmd)
            }
            cmd if cmd.starts_with("s/") => self.substitute(address, &cmd[1..]),
            cmd if address.is_none() => {
                let (verb, path) = cmd.split_once(char::is_whitespace).unwrap_or((cmd, ""));
                match verb {
                    "w" | "wq" | "x" => Ok(Action::Save {
                        path: path.trim(),
                        quit: verb != "w",
                    }),
                    _ => Err("Unknown editor command. Use h for help.".into()),
                }
            }
            _ => Err("Invalid addressed editor command.".into()),
        }
    }

    fn check_size(&self) -> Result<(), &'static str> {
        let separators = self.lines.len().saturating_sub(1)
            + usize::from(self.final_newline && !self.lines.is_empty());
        if self.lines.len() > MAX_LINES
            || self.lines.iter().map(|line| line.len()).sum::<usize>() + separators > MAX_BYTES
        {
            return Err("Editor buffer exceeds 1 MiB or 16384 lines.");
        }
        Ok(())
    }

    fn addresses<'a>(&self, input: &'a str) -> Result<(Option<AddressRange>, &'a str), String> {
        if let Some(rest) = input.strip_prefix('%') {
            return Ok((Some((1, self.lines.len())), rest));
        }
        let (first, rest) = self.address(input)?;
        let rest = rest.trim_start();
        if let Some(after_comma) = rest.strip_prefix(',') {
            let (last, command) = self.address(after_comma.trim_start())?;
            return Ok((
                Some((first.unwrap_or(1), last.unwrap_or(self.lines.len()))),
                command,
            ));
        }
        Ok((first.map(|line| (line, line)), rest))
    }

    fn address<'a>(&self, input: &'a str) -> Result<(Option<usize>, &'a str), String> {
        if let Some(rest) = input.strip_prefix('.') {
            return Ok((Some(self.cursor), rest));
        }
        if let Some(rest) = input.strip_prefix('$') {
            return Ok((Some(self.lines.len()), rest));
        }
        let digits = input.bytes().take_while(u8::is_ascii_digit).count();
        if digits == 0 {
            return Ok((None, input));
        }
        let number = input[..digits]
            .parse()
            .map_err(|_| "Invalid line number.")?;
        Ok((Some(number), &input[digits..]))
    }

    fn line_range(&self, address: Option<AddressRange>) -> Result<Range<usize>, String> {
        let (start, end) = address.unwrap_or((self.cursor, self.cursor));
        if start == 0 || start > end || end > self.lines.len() {
            return Err("Line address is out of range.".into());
        }
        Ok(start - 1..end)
    }

    fn insert_after(&mut self, index: usize) -> Result<Action<'static>, String> {
        if index > self.lines.len() {
            return Err("Line address is out of range.".into());
        }
        self.insertion = Some(index);
        Ok(Action::Output(String::new()))
    }

    fn delete(&mut self, range: Range<usize>) {
        let start = range.start;
        if range.end == self.lines.len() {
            self.final_newline = start > 0;
        }
        self.lines.drain(range);
        self.cursor = (start + 1).min(self.lines.len());
        self.dirty = true;
    }

    fn print(&mut self, range: Range<usize>, numbered: bool) -> String {
        let mut output = String::new();
        self.cursor = range.end;
        for index in range {
            if numbered {
                let _ = write!(output, "{}\t", index + 1);
            }
            output.push_str(&self.lines[index]);
            output.push('\n');
        }
        output
    }

    fn search(&mut self, command: &str) -> Result<Action<'static>, String> {
        let backward = command.starts_with('?');
        let delimiter = if backward { '?' } else { '/' };
        let (pattern, rest) = delimited(&command[1..], delimiter)?;
        if !rest.is_empty() {
            return Err("Unexpected text after the search pattern.".into());
        }
        let regex = compile(&pattern)?;
        let count = self.lines.len();
        let start = if backward {
            self.cursor.saturating_sub(1)
        } else {
            self.cursor
        };
        for offset in 0..count {
            let index = if backward {
                (start + count - 1 - offset) % count
            } else {
                (start + offset) % count
            };
            if regex.is_match(&self.lines[index]) {
                return Ok(Action::Output(self.print(index..index + 1, false)));
            }
        }
        Err("Pattern not found.".into())
    }

    fn substitute(
        &mut self,
        address: Option<AddressRange>,
        args: &str,
    ) -> Result<Action<'static>, String> {
        let (pattern, rest) = delimited(&args[1..], '/')?;
        let (replacement, flags) = delimited(rest, '/')?;
        let global = match flags {
            "" => false,
            "g" => true,
            _ => return Err("Unknown substitution flag.".into()),
        };
        let regex = compile(&pattern)?;
        let range = self.line_range(address)?;
        let mut changed = false;
        let mut budget = MAX_MATCH_WORK;
        let mut bytes = self.lines.iter().map(|line| line.len()).sum::<usize>();
        for index in range.clone() {
            let line = &self.lines[index];
            let mut matches = regex.find_iter(line);
            let mut output = String::new();
            let mut end = 0;
            let mut matched = false;
            loop {
                // Each search may scan the entire remaining suffix.
                budget = budget
                    .checked_sub(line.len().saturating_sub(end).max(1))
                    .ok_or("Substitution exceeds the editor matching budget.")?;
                let Some(found) = matches.next() else { break };
                let chunk = &line[end..found.start()];
                if bytes - line.len() + output.len() + chunk.len() + replacement.len() > MAX_BYTES {
                    return Err("Editor buffer exceeds 1 MiB.".into());
                }
                output.push_str(chunk);
                output.push_str(&replacement);
                end = found.end();
                matched = true;
                if !global {
                    break;
                }
            }
            if matched {
                output.push_str(&line[end..]);
                bytes = bytes - line.len() + output.len();
                self.lines[index] = output.into();
                changed = true;
            }
        }
        if !changed {
            return Err("Pattern not found.".into());
        }
        self.check_size()?;
        self.cursor = range.end;
        self.dirty = true;
        Ok(Action::Output(String::new()))
    }
}

fn compile(pattern: &str) -> Result<Regex, String> {
    RegexBuilder::new(pattern)
        .size_limit(MAX_BYTES)
        .build()
        .map_err(|error| format!("Invalid pattern: {error}"))
}

fn delimited(input: &str, delimiter: char) -> Result<(String, &str), String> {
    let mut value = String::new();
    let mut chars = input.char_indices();
    while let Some((index, ch)) = chars.next() {
        if ch == delimiter {
            return Ok((value, &input[index + ch.len_utf8()..]));
        }
        if ch == '\\'
            && let Some((_, escaped)) = chars.next()
        {
            if escaped != delimiter {
                value.push(ch);
            }
            value.push(escaped);
        } else {
            value.push(ch);
        }
    }
    Err("Missing closing delimiter.".into())
}
