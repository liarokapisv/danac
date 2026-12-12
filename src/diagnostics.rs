//! Compiler diagnostics and their rendering.

use codespan_reporting::diagnostic::{Diagnostic as CsDiagnostic, Label, Severity as CsSeverity};
use codespan_reporting::files::SimpleFile;
use codespan_reporting::term;
use rowan::TextRange;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Severity {
    Error,
    Warning,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Diagnostic {
    pub severity: Severity,
    /// Stable, kebab-case identifier, e.g. `undefined-variable`.
    pub code: &'static str,
    pub message: String,
    pub range: TextRange,
    /// Text under the primary caret.
    pub label: Option<String>,
    pub secondary: Vec<(TextRange, String)>,
    pub notes: Vec<String>,
}

impl Diagnostic {
    pub fn error(code: &'static str, range: TextRange, message: impl Into<String>) -> Self {
        Diagnostic {
            severity: Severity::Error,
            code,
            message: message.into(),
            range,
            label: None,
            secondary: Vec::new(),
            notes: Vec::new(),
        }
    }

    pub fn with_label(mut self, label: impl Into<String>) -> Self {
        self.label = Some(label.into());
        self
    }

    pub fn with_secondary(mut self, range: TextRange, label: impl Into<String>) -> Self {
        self.secondary.push((range, label.into()));
        self
    }

    pub fn with_note(mut self, note: impl Into<String>) -> Self {
        self.notes.push(note.into());
        self
    }

    pub fn is_error(&self) -> bool {
        self.severity == Severity::Error
    }

    fn to_codespan(&self) -> CsDiagnostic<()> {
        let severity = match self.severity {
            Severity::Error => CsSeverity::Error,
            Severity::Warning => CsSeverity::Warning,
        };
        let mut labels = vec![
            Label::primary((), self.range).with_message(self.label.clone().unwrap_or_default()),
        ];
        labels.extend(
            self.secondary
                .iter()
                .map(|(r, m)| Label::secondary((), *r).with_message(m.clone())),
        );
        CsDiagnostic::new(severity)
            .with_code(self.code)
            .with_message(&self.message)
            .with_labels(labels)
            .with_notes(self.notes.clone())
    }
}

/// Render diagnostics as plain text (no colour).
pub fn render_plain(file_name: &str, text: &str, diagnostics: &[Diagnostic]) -> String {
    let file = SimpleFile::new(file_name, text);
    let config = term::Config::default();
    let mut out = String::new();
    for d in diagnostics {
        term::emit_to_string(&mut out, &config, &file, &d.to_codespan())
            .expect("diagnostic ranges are in bounds");
    }
    out
}

/// Render diagnostics to stderr, coloured when it is a terminal.
pub fn emit_stderr(file_name: &str, text: &str, diagnostics: &[Diagnostic]) {
    use term::termcolor::{ColorChoice, StandardStream};
    let file = SimpleFile::new(file_name, text);
    let config = term::Config::default();
    use std::io::IsTerminal;
    let choice = if std::io::stderr().is_terminal() {
        ColorChoice::Auto
    } else {
        ColorChoice::Never
    };
    let stream = StandardStream::stderr(choice);
    let mut lock = stream.lock();
    for d in diagnostics {
        let _ = term::emit_to_write_style(&mut lock, &config, &file, &d.to_codespan());
    }
}
