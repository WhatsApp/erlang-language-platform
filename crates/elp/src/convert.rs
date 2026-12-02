/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

use std::path::Path;
use std::str::FromStr;

use anyhow::Result;
use anyhow::anyhow;
use elp_ide::TextRange;
use elp_ide::TextSize;
use elp_ide::diagnostics::Diagnostic;
use elp_ide::diagnostics::DiagnosticCode;
use elp_ide::diagnostics::DiagnosticExtra;
use elp_ide::diagnostics::DiagnosticTag;
use elp_ide::diagnostics::PlaceholderBinding;
use elp_ide::diagnostics::RelatedInformation;
use elp_ide::diagnostics::Severity;
use elp_ide::elp_ide_db::EqwalizerDiagnostic;
use elp_ide::elp_ide_db::LineIndex;
use elp_ide::elp_ide_db::assists::AssistContextDiagnostic;
use elp_ide::elp_ide_db::assists::AssistContextDiagnosticCode;
use elp_ide::elp_ide_db::elp_base_db::AbsPath;
use elp_ide::elp_ide_db::elp_base_db::AbsPathBuf;
use elp_ide::elp_ide_db::elp_base_db::FileId;
use elp_ide::elp_ide_db::elp_base_db::VfsPath;
use lsp_types::DiagnosticRelatedInformation;
use lsp_types::Location;
use lsp_types::Uri;
use paths::Utf8Component;
use paths::Utf8Prefix;

use crate::arc_types;
use crate::from_proto;

pub fn abs_path(uri: &lsp_types::Uri) -> Result<AbsPathBuf> {
    let path = uri
        .to_file_path()
        .map_err(|()| anyhow!("URI '{uri}' is not a file"))?;

    #[cfg(windows)]
    let path = dunce::canonicalize(&path).unwrap_or(path);

    Ok(AbsPathBuf::assert_utf8(path))
}

pub fn vfs_path(uri: &lsp_types::Uri) -> Result<VfsPath> {
    abs_path(uri).map(VfsPath::from)
}

pub fn range(line_index: &LineIndex, range: TextRange) -> lsp_types::Range {
    let start = position(line_index, range.start());
    let end = position(line_index, range.end());
    lsp_types::Range::new(start, end)
}

pub fn position(line_index: &LineIndex, offset: TextSize) -> lsp_types::Position {
    let line_col = line_index.line_col(offset);
    lsp_types::Position::new(line_col.line, line_col.col_utf16)
}

pub fn diagnostic_severity(severity: Severity) -> lsp_types::DiagnosticSeverity {
    match severity {
        Severity::Error => lsp_types::DiagnosticSeverity::Error,
        Severity::Warning => lsp_types::DiagnosticSeverity::Warning,
        Severity::WeakWarning => lsp_types::DiagnosticSeverity::Hint,
        Severity::Information => lsp_types::DiagnosticSeverity::Information,
    }
}

pub fn ide_to_lsp_diagnostic<F>(
    line_index: &LineIndex,
    d: &Diagnostic,
    get_file_info: F,
) -> lsp_types::Diagnostic
where
    F: Fn(FileId) -> Option<(LineIndex, Uri)>,
{
    let code_description = match &d.code_doc_uri {
        Some(uri) => match lsp_types::Uri::from_str(uri) {
            Ok(href) => Some(lsp_types::CodeDescription { href }),
            Err(_) => None,
        },
        None => None,
    };
    let (source, code) = match &d.code {
        DiagnosticCode::Eqwalizer(code) => (Some("eqWAlizer".into()), code.clone()),
        _ => (Some("elp".into()), d.code.to_string()),
    };
    lsp_types::Diagnostic {
        range: range(line_index, d.range),
        severity: Some(diagnostic_severity(d.severity)),
        code: Some(lsp_types::Code::String(code)),
        code_description,
        source,
        message: lsp_types::Message::String(d.message.clone()),
        related_information: from_related(get_file_info, &d.related_info),
        tags: d.tag.as_ref().map(lsp_diagnostic_tags),
        data: None,
    }
}

fn lsp_diagnostic_tags(d: &DiagnosticTag) -> Vec<lsp_types::DiagnosticTag> {
    match d {
        DiagnosticTag::Unused => vec![lsp_types::DiagnosticTag::Unnecessary],
        DiagnosticTag::Deprecated => vec![lsp_types::DiagnosticTag::Deprecated],
    }
}

pub fn lsp_to_assist_context_diagnostic(
    line_index: &LineIndex,
    d: lsp_types::Diagnostic,
) -> Option<AssistContextDiagnostic> {
    let range = from_proto::safe_text_range(line_index, d.range)?;
    let message = match d.message {
        lsp_types::Message::String(message) => message,
        lsp_types::Message::MarkupContent(content) => content.value,
    };
    if let Some(lsp_types::Code::String(code)) = d.code {
        match AssistContextDiagnosticCode::from_str(&code) {
            Ok(code) => Some(AssistContextDiagnostic::new(code, message, range)),
            Err(_) => None,
        }
    } else {
        None
    }
}

pub fn eqwalizer_to_arc_diagnostic(
    d: &EqwalizerDiagnostic,
    line_index: &LineIndex,
    relative_path: &Path,
) -> arc_types::Diagnostic {
    let pos = position(line_index, d.range.start());
    let line_num = pos.line + 1;
    let character = Some(pos.character + 1);
    let end_pos = position(line_index, d.range.end());
    let end_line = end_pos.line + 1;
    let end_character = end_pos.character + 1;
    let severity = arc_types::Severity::Error;
    // formatting: https://fburl.com/max_wiki_link_to_phabricator_rich_text
    let explanation = match &d.explanation {
        Some(s) => format!("```\n{s}\n```"),
        None => "".to_string(),
    };
    let link = format!("> [docs on `{}`]({})", d.code, d.uri);
    let message = format!(
        "```lang=error,counterexample
{}
{}
```
{}
{}",
        d.expr_string(),
        d.message,
        explanation,
        link
    );
    let name = format!("eqWAlizer: {}", d.code);
    arc_types::Diagnostic::new(
        relative_path,
        line_num,
        character,
        severity,
        name,
        message,
        d.expression.clone(),
        None,
    )
    .with_end_position(end_line, end_character)
}

fn from_related<F>(
    get_file_info: F,
    r: &Option<Vec<RelatedInformation>>,
) -> Option<Vec<DiagnosticRelatedInformation>>
where
    F: Fn(elp_ide::elp_ide_db::elp_base_db::FileId) -> Option<(LineIndex, Uri)>,
{
    r.as_ref().map(|ri| {
        ri.iter()
            .filter_map(|i| {
                // Get the line index and URI for the file that contains the related information
                let (line_index, uri) = get_file_info(i.file_id)?;
                let location = Location {
                    range: range(&line_index, i.range),
                    uri,
                };
                Some(DiagnosticRelatedInformation {
                    location,
                    message: i.message.clone(),
                })
            })
            .collect()
    })
}

// Taken from rust-analyzer to_proto.rs

/// Returns a `Uri` object from a given path, will lowercase drive letters if present.
/// This will only happen when processing windows paths.
///
/// When processing non-windows path, this is essentially the same as `Uri::from_file_path`.
pub(crate) fn uri_from_abs_path(path: &AbsPath) -> lsp_types::Uri {
    let uri = lsp_types::Uri::from_file_path(path).unwrap();
    match path.components().next() {
        Some(Utf8Component::Prefix(prefix))
            if matches!(
                prefix.kind(),
                Utf8Prefix::Disk(_) | Utf8Prefix::VerbatimDisk(_)
            ) =>
        {
            // Need to lowercase driver letter
        }
        _ => return uri,
    }

    let driver_letter_range = {
        let mut segments = uri.as_str().splitn(3, ':');
        let start = match segments.next() {
            Some(scheme) => scheme.len() + ':'.len_utf8(),
            None => return uri,
        };
        match segments.next() {
            Some(drive_letter) => start..(start + drive_letter.len()),
            None => return uri,
        }
    };

    // Note: lowercasing the `path` itself doesn't help, the `Uri::parse`
    // machinery *also* canonicalizes the drive letter. So, just massage the
    // string in place.
    let mut uri = uri.as_str().to_owned();
    uri[driver_letter_range].make_ascii_lowercase();
    lsp_types::Uri::from_str(&uri).unwrap()
}

fn ide_to_arc_severity(severity: Severity) -> arc_types::Severity {
    match severity {
        Severity::Error => arc_types::Severity::Error,
        Severity::Warning => arc_types::Severity::Warning,
        Severity::WeakWarning => arc_types::Severity::Disabled,
        Severity::Information => arc_types::Severity::Advice,
    }
}

pub fn ide_to_arc_diagnostic(
    line_index: &LineIndex,
    path: &Path,
    diagnostic: &Diagnostic,
    use_cli_severity: bool,
) -> arc_types::Diagnostic {
    let pos = position(line_index, diagnostic.range.start());
    let line_num = pos.line + 1;
    let character = Some(pos.character + 1);
    let end_pos = position(line_index, diagnostic.range.end());
    let end_line = end_pos.line + 1;
    let end_character = end_pos.character + 1;
    let message = diagnostic.message.clone();
    let description = match diagnostic.code.as_uri() {
        Some(uri) => format!("{message}\n\nFor more information see: {uri}"),
        None => message,
    };
    let severity = diagnostic.severity(use_cli_severity);
    // A config-declared lint documents itself; only fall back to the error index.
    let doc_path = diagnostic
        .doc_path_override
        .clone()
        .or_else(|| diagnostic.code.as_doc_path());
    let mut arc = arc_types::Diagnostic::new(
        path,
        line_num,
        character,
        ide_to_arc_severity(severity),
        diagnostic.code.as_labeled_code(),
        description,
        None,
        doc_path,
    )
    .with_end_position(end_line, end_character);
    if let Some(extra) = diagnostic.extra.as_ref() {
        arc = apply_diagnostic_extra(arc, line_index, extra);
    }
    arc
}

fn apply_diagnostic_extra(
    arc: arc_types::Diagnostic,
    line_index: &LineIndex,
    extra: &DiagnosticExtra,
) -> arc_types::Diagnostic {
    match extra {
        DiagnosticExtra::Ssr {
            pattern_label,
            placeholders,
        } => {
            let bindings = placeholders
                .iter()
                .map(|p| placeholder_to_arc(line_index, p))
                .collect();
            arc.with_ssr(pattern_label.clone(), bindings)
        }
    }
}

fn placeholder_to_arc(
    line_index: &LineIndex,
    placeholder: &PlaceholderBinding,
) -> arc_types::PlaceholderBinding {
    let start = position(line_index, placeholder.range.start());
    let end = position(line_index, placeholder.range.end());
    arc_types::PlaceholderBinding {
        name: placeholder.name.clone(),
        text: placeholder.text.clone(),
        start_line: start.line + 1,
        start_char: start.character + 1,
        end_line: end.line + 1,
        end_char: end.character + 1,
    }
}

pub struct ArcFix {
    pub line: u32,
    pub char: Option<u32>,
    pub original: String,
    pub replacement: String,
}

/// Extract fix information from a diagnostic's attached fixes.
/// Returns an [`ArcFix`] with the `original` text and its `replacement`,
/// suitable for the arc lint auto-fix protocol.
///
/// Skips `elp:ignore` / `elp:fixme` suppression assists and fixes that
/// span multiple files.
pub fn extract_arc_fix(
    diagnostic: &Diagnostic,
    line_index: &LineIndex,
    file_id: FileId,
    file_text: &str,
) -> Option<ArcFix> {
    let fixes = diagnostic.fixes.as_ref()?;
    for fix in fixes {
        // Skip ignore/fixme suppression fixes
        if let Some(group) = &fix.group
            && (group.0 == "ignore" || group.0 == "fixme")
        {
            continue;
        }
        let source_change = match fix.source_change.as_ref() {
            Some(sc) => sc,
            None => continue,
        };
        // Only handle single-file fixes for the current file
        if source_change.source_file_edits.len() != 1 {
            continue;
        }
        let text_edit = match source_change.source_file_edits.get(&file_id) {
            Some(te) => te,
            None => continue,
        };
        let indels: Vec<_> = text_edit.iter().collect();
        if indels.is_empty() {
            continue;
        }
        // Compute original/replacement from indels
        let first_start = indels.first().unwrap().delete.start();
        let last_end = indels.last().unwrap().delete.end();
        let original = &file_text[usize::from(first_start)..usize::from(last_end)];
        let mut replacement = String::new();
        let mut cursor = first_start;
        for indel in &indels {
            // Unchanged text between previous edit and this one
            replacement
                .push_str(&file_text[usize::from(cursor)..usize::from(indel.delete.start())]);
            replacement.push_str(&indel.insert);
            cursor = indel.delete.end();
        }
        // Compute 1-based line/char for the start of original
        let pos = position(line_index, first_start);
        return Some(ArcFix {
            line: pos.line + 1,
            char: Some(pos.character + 1),
            original: original.to_string(),
            replacement,
        });
    }
    None
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::fs;

    #[test]
    fn abs_path_handles_case_mismatch_on_case_insensitive_filesystem() {
        let temp_dir = tempfile::TempDir::new().unwrap();
        let actual_dir = temp_dir.path().join("ElpCaseSegmentXYZ");
        fs::create_dir(&actual_dir).unwrap();
        let lowercase_dir = temp_dir.path().join("elpcasesegmentxyz");
        if !lowercase_dir.exists() {
            return;
        }

        let actual_file = actual_dir.join("test.erl");
        fs::write(&actual_file, "").unwrap();

        let actual_file = dunce::canonicalize(&actual_file).unwrap();
        let abs = AbsPathBuf::assert_utf8(actual_file);

        let uri = uri_from_abs_path(&abs);
        let mismatched_uri = Uri::from_str(
            &uri.to_string()
                .replace("ElpCaseSegmentXYZ", "elpcasesegmentxyz"),
        )
        .unwrap();

        assert_eq!(abs_path(&mismatched_uri).unwrap(), abs);
    }
}
