use std::{fmt::{Display, Formatter}, fs::File, io::{self, Read}, path::{Path, PathBuf}};

use color_print::cformat;

use crate::symbol::SymbolTable;

pub mod symbol;

#[macro_export]
macro_rules! error {
    (in $sink:expr; $span:expr => $($tt:tt)*) => {
        $sink.emit(error!($span => $($tt)*))
    };
    ($span:expr => $($tt:tt)*) => {
        ::diagnostic::Diagnostic::new_error(format!($($tt)*), $span)
    };
}

#[macro_export]
macro_rules! warning {
    (in $sink:expr; $span:expr => $($tt:tt)*) => {
        $sink.emit(warning!($span => $($tt)*))
    };
    ($span:expr => $($tt:tt)*) => {
        ::diagnostic::Diagnostic::new_warning(format!($($tt)*), $span)
    };
}

#[derive(Default, Debug, Clone, PartialEq, Eq)]
pub struct DiagnosticSink {
    emitted: Vec<Diagnostic>,
    fatal: bool,
}

impl DiagnosticSink {
    pub fn new() -> Self {
        Self { emitted: Vec::new(), fatal: false }
    }

    pub fn emit(&mut self, diagnostic: Diagnostic) {
        if matches!(diagnostic.level, DiagnosticLevel::Error) {
            self.fatal = true;
        }
        self.emitted.push(diagnostic);
    }

    pub fn emit_or<T>(&mut self, res: Result<T, Diagnostic>, def: T) -> T {
        match res {
            Ok(t) => t,
            Err(err) => {
                self.emit(err);
                def
            }
        }
    }

    pub fn fatal(&self) -> bool {
        self.fatal
    }

    pub fn display_errors(self, source_map: &SourceMap) -> String {
        self.emitted.into_iter()
            .map(|diagnostic| diagnostic.display(source_map))
            .fold(None, |acc: Option<String>, curr| {
                match acc {
                    Some(mut str) => {
                        str.push_str("\n\n");
                        str.push_str(&curr);
                        Some(str)
                    }
                    None => Some(curr),
                }
            })
            .unwrap_or(String::new())
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Diagnostic {
    pub message: String,
    pub span: Span,
    pub level: DiagnosticLevel,
}

impl Diagnostic {
    pub fn new_error(message: String, span: Span) -> Self {
        Diagnostic { message, span, level: DiagnosticLevel::Error }
    }

    pub fn new_warning(message: String, span: Span) -> Self {
        Diagnostic { message, span, level: DiagnosticLevel::Warning }
    }

    pub fn display(&self, source_map: &SourceMap) -> String {
        cformat!("<s>{}: {}</>\n  in <g>{}:{}:{}</>:\n\n{}",
            self.level.display_color(),
            self.message,
            source_map.get_source(self.span.source).0.display(),
            self.span.start.line,
            self.span.start.col,
            self.display_file_preview(source_map),
        )
    }

    fn display_file_preview(&self, source_map: &SourceMap) -> String {
        let start = self.span.start;
        let end = self.span.end;
        if start.line == 0 {
            return String::new();
        }

        let src = &source_map.get_source(self.span.source).1;
        let mut lines = src.lines();
        let first_line = lines.nth((start.line - 1) as usize)
            .unwrap_or("");
        if start.line != end.line {
            let rest = lines.take((end.line - start.line) as usize)
                .fold(String::new(), |mut acc, curr| {
                    acc.push_str(&cformat!("\n<s>{}</> {curr}", self.level.in_color("|")));
                    acc
                });
            let first_spaces = "-".repeat((start.col) as usize);
            let end_spaces = "_".repeat((end.col) as usize);
            cformat!("  {first_line}\
                \n{}\
                {rest}\
                \n{}",
                self.level.in_color(cformat!("<s>/{first_spaces}^</>")),
                self.level.in_color(cformat!("<s>\\{end_spaces}^ {}</>", self.message)),
            )
        } else {
            let spaces = " ".repeat((start.col.saturating_sub(1)) as usize);
            let arrows = "^".repeat((end.col + 1 - start.col) as usize);

            cformat!("  {first_line}\n  {spaces}<s>{}</>", self.level.in_color(format!("{} {}", arrows, self.message)))
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum DiagnosticLevel {
    Error,
    Warning,
}

impl Display for DiagnosticLevel {
    fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Error => write!(f, "error"),
            Self::Warning => write!(f, "warning"),
        }
    }
}

impl DiagnosticLevel {
    pub fn display_color(&self) -> String {
        self.in_color(self)
    }

    pub fn in_color(&self, f: impl Display) -> String {
        match self {
            Self::Error => cformat!("<r>{f}</>"),
            Self::Warning => cformat!("<y>{f}</>"),
        }
    }
}

pub trait DiagnosticError {
    fn into_diagnostic(self, symbol_table: &SymbolTable) -> Diagnostic where Self: Sized;
}

#[derive(Debug)]
pub struct SourceMap {
    sources: Vec<(PathBuf, String)>,
    root: PathBuf,
}

impl SourceMap {
    pub fn new(root: PathBuf) -> Self {
        Self { sources: Vec::new(), root }
    }

    pub fn root(&self) -> &Path {
        &self.root
    }

    pub fn is_parent(&self, parent: FileId, child: FileId) -> bool {
        // assume paths share a root
        let parent = &self.get_source(parent).0;
        let child = &self.get_source(child).0;

        if parent == child {
            return true;
        }

        let mut parent_module = parent.clone();
        parent_module.set_extension("");

        child.starts_with(parent_module)
    }

    pub fn load(&mut self, path: impl AsRef<Path>) -> Result<FileId, LoadError> {
        let path = self.root.join(path.as_ref());
        match self.find_id(&path) {
            Some(file_id) => Ok(file_id),
            None => {
                let mut file = File::open(&path).map_err(LoadError::FileNotFound)?;
                let mut content = String::new();
                file.read_to_string(&mut content).map_err(LoadError::UnableToRead)?;
                Ok(self.add_source(path, content))
            }
        }
    }

    pub fn add_source(&mut self, path: PathBuf, source: String) -> FileId {
        self.sources.push((path, source));
        FileId(self.sources.len() - 1)
    }

    pub fn get_source(&self, id: FileId) -> &(PathBuf, String) {
        &self.sources[id.0]
    }

    pub fn find_id(&self, path: &Path) -> Option<FileId> {
        self.sources.iter()
            .enumerate()
            .find_map(|(i, (source, _))| (source == path).then_some(FileId(i)))
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct FileId(usize);

#[derive(thiserror::Error, Debug)]
pub enum LoadError {
    #[error("{0}")]
    FileNotFound(io::Error),
    #[error("{0}")]
    UnableToRead(io::Error),
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Span {
    source: FileId,
    start: Location,
    end: Location,
}

impl Span {
    pub fn new(source: FileId, start: Location, end: Location) -> Self {
        Self { source, start, end }
    }

    pub fn new_width(source: FileId, line: u32, col: u32, width: u32) -> Self {
        Self { source, start: Location { line, col }, end: Location { line, col: col + width.saturating_sub(1) } }
    }

    pub fn new_single(source: FileId, line: u32, col: u32) -> Self {
        Self::new_width(source, line, col, 1)
    }

    pub fn containing(self, other: Span) -> Self {
        if self.source != other.source {
            panic!("cannot span across files")
        }
        Self { source: self.source, start: self.start.min(other.start), end: self.end.max(other.end) }
    }

    pub fn source(self) -> FileId {
        self.source
    }

    pub fn start(self) -> Location {
        self.start
    }

    pub fn end(self) -> Location {
        self.end
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub struct Location {
    pub line: u32,
    pub col: u32,
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_is_parent() {
        let mut source_map = SourceMap::new("/".into());
        let foo_a = source_map.add_source("/foo/a.la".into(), "".into());
        let foo_a2 = source_map.add_source("/foo/a.la".into(), "".into());

        let foo_b = source_map.add_source("/foo/b.la".into(), "".into());
        let foo_a_b = source_map.add_source("/foo/a/b.la".into(), "".into());

        let bar_a = source_map.add_source("/bar/a.la".into(), "".into());

        assert!(source_map.is_parent(foo_a, foo_a2));
        assert!(source_map.is_parent(foo_a, foo_a_b));
        assert!(!source_map.is_parent(foo_a, foo_b));
        assert!(!source_map.is_parent(foo_a_b, foo_a));
        assert!(!source_map.is_parent(foo_a, bar_a));
    }
}

