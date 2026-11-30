/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

use std::collections::BTreeMap;
use std::fmt;
use std::io::BufRead;
use std::io::Cursor;
use std::io::Read;
use std::path::PathBuf;

use eetf;
use eetf::Term;
use elp_syntax::SmolStr;
use elp_types_db::StringId;
use elp_types_db::eqwalizer::AST;
pub use elp_types_db::eqwalizer::Id;
pub use elp_types_db::eqwalizer::Pos;
pub use elp_types_db::eqwalizer::RemoteId;
use elp_types_db::eqwalizer::form::ExternalForm;
use elp_types_db::eqwalizer::invalid_diagnostics::Invalid;

pub mod auto_import;
pub mod compiler_macro;
pub mod contractivity;
pub mod convert;
pub mod convert_types;
pub mod expand;
pub mod preprocess;
pub mod stub;
pub mod subst;
pub mod trans_valid;
pub mod variance;

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Error {
    ParseError,
    DecodeError(String),
    ModuleNotFound(String),
    BEAMNotFound(PathBuf),
    InvalidBEAM,
    ConversionError(ConversionError),
    TypeConversionError(TypeConversionError),
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Visibility {
    Public,
    Private,
}

impl From<eetf::DecodeError> for Error {
    fn from(err: eetf::DecodeError) -> Self {
        let message = err.to_string();
        Error::DecodeError(message)
    }
}

impl From<ConversionError> for Error {
    fn from(err: ConversionError) -> Self {
        Error::ConversionError(err)
    }
}

impl fmt::Display for Error {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        let message: String = match self {
            Error::DecodeError(msg) => {
                format!("EETF decoding failed with {msg}")
            }
            err => format!("{err:?}"),
        };
        write!(f, "eqWAlizer error:\n{message}")
    }
}

impl std::error::Error for Error {}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ConversionError {
    InvalidForm,
    InvalidFile,
    InvalidDecode,
    InvalidLocation,
    InvalidID,
    InvalidVarName,
    InvalidName,
    InvalidFixme,
    InvalidClause,
    InvalidRecordField,
    InvalidAtomLit,
    InvalidIntLit,
    InvalidExpr,
    InvalidRecordUpdateField,
    InvalidMapAssoc,
    InvalidKV,
    InvalidRecordFieldExpr,
    InvalidRecordFieldName,
    InvalidBinaryElem,
    InvalidPattern,
    InvalidPatBinaryElem,
    InvalidPatRecordFieldGen,
    InvalidPatRecordFieldNamed,
    InvalidKVPattern,
    InvalidGuard,
    InvalidTest,
    InvalidRecordFieldTest,
    InvalidKVTest,
    InvalidFunSpec,
    InvalidFunConstraint,
    InvalidPropType,
    InvalidRecordRefinedField,
    InvalidType,
    InvalidForms,
    InvalidNativeRecordField,
    InvalidNativeRecordFieldExpr,
    UnknownBuiltin(String, usize),
    /// An expression or pattern that is not valid abstract code. ELP's own
    /// parser never produces one: it comes from a parse transform.
    InvalidCode {
        pos: Option<Pos>,
    },
}

impl fmt::Display for ConversionError {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        let message: String = match self {
            ConversionError::UnknownBuiltin(name, arity) => {
                format!("unknown builtin {name}/{arity}")
            }
            ConversionError::InvalidCode { .. } => "invalid abstract code".to_string(),
            // All other cases are variants without parameters,
            // printing their name is enough info to debug
            err => format!("{err:?}"),
        };
        write!(f, "eqWAlizer AST conversion failed with {message}")
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum TypeConversionError {
    ErrorInFunType(Invalid),
    ErrorInTypeDecl(Invalid),
    UnexpectedVariable(SmolStr),
    UnexpectedEmptyMap,
    UnexpectedType,
    UnknownBuiltin(String, usize),
    UnexpectedShapeProp,
}

impl fmt::Display for TypeConversionError {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        let message: String = match self {
            TypeConversionError::UnknownBuiltin(name, arity) => {
                format!("unknown builtin {name}/{arity}")
            }
            err => format!("{err:?}"),
        };
        write!(f, "eqWAlizer stub expansion failed with {message}")
    }
}

pub fn from_bytes(bytes: &Vec<u8>, filter_stub: bool) -> Result<AST, Error> {
    let term = eetf::Term::decode(Cursor::new(bytes))?;
    if let Term::Tuple(res) = term
        && let [Term::Atom(ok), forms, _] = &res.elements[..]
        && ok.name == "ok"
    {
        let converted_forms = convert::convert_forms(forms, false, filter_stub)?;
        return Ok(preprocess::preprocess(converted_forms));
    }
    Err(Error::ConversionError(ConversionError::InvalidDecode))
}

pub fn from_beam(bytes: &Vec<u8>) -> Result<AST, Error> {
    let mut cursor = Cursor::new(bytes);
    let mut buf: [u8; 4] = [0; 4];
    let mut tag: [u8; 4] = [0; 4];

    // "FOR1"
    cursor.read(&mut buf).map_err(|_| Error::InvalidBEAM)?;
    if &buf != b"FOR1" {
        return Err(Error::InvalidBEAM);
    }
    // length
    cursor.read(&mut buf).map_err(|_| Error::InvalidBEAM)?;
    // BEAM
    cursor.read(&mut buf).map_err(|_| Error::InvalidBEAM)?;
    if &buf != b"BEAM" {
        return Err(Error::InvalidBEAM);
    }
    while (bytes.len() as u64) - cursor.position() > 8 {
        cursor.read(&mut tag).map_err(|_| Error::InvalidBEAM)?;
        cursor.read(&mut buf).map_err(|_| Error::InvalidBEAM)?;
        let length = u32::from_be_bytes(buf);
        if &tag == b"Dbgi" || &tag == b"Abst" {
            let start = cursor.position() as usize;
            let chunk = bytes
                .get(start..start + length as usize)
                .ok_or(Error::InvalidBEAM)?;
            let t1 = Term::decode(chunk)?;
            if let Term::Tuple(terms) = t1
                && let Term::Tuple(terms) = &terms.elements[2]
            {
                let ast = &terms.elements[0];
                return Ok(convert::convert_forms(ast, true, true)?);
            }
        } else {
            cursor.consume(((length + 3) & !3) as usize);
        }
    }
    Err(Error::InvalidBEAM)
}

pub fn type_ids(ast: &AST) -> BTreeMap<Id, Visibility> {
    let mut type_ids = BTreeMap::default();
    for form in &ast.forms {
        match form {
            ExternalForm::ExportType(tys) => {
                for ty in &tys.types {
                    type_ids.insert(ty.clone(), Visibility::Public);
                }
            }
            ExternalForm::ExternalTypeDecl(d) => {
                type_ids.entry(d.id.clone()).or_insert(Visibility::Private);
            }
            _ => {}
        }
    }
    type_ids
}

pub fn native_rec_ids(ast: &AST) -> BTreeMap<StringId, Visibility> {
    let mut native_rec_ids = BTreeMap::default();
    for form in &ast.forms {
        match form {
            ExternalForm::ExportNativeRecord(e) => {
                for name in &e.names {
                    native_rec_ids.insert(*name, Visibility::Public);
                }
            }
            ExternalForm::ExternalNativeRecDecl(d) => {
                native_rec_ids.entry(d.name).or_insert(Visibility::Private);
            }
            _ => {}
        }
    }
    native_rec_ids
}

pub fn to_bytes(ast: &Vec<&ExternalForm>) -> Vec<u8> {
    serde_json::to_vec(ast).expect("ExternamForms should be JSON serializable")
}

#[cfg(test)]
mod tests {
    use elp_base_db::FileId;
    use elp_base_db::assert_eq_expected;
    use elp_erlang_service::Connection;
    use elp_erlang_service::Format;
    use elp_erlang_service::IncludeType;
    use elp_erlang_service::ParseRequest;

    use super::*;

    fn convert_native(path: &str, include_path: Option<&str>, filter_stub: bool) -> AST {
        let source = if include_path.is_some() {
            "-module(main).\n-include(\"header.hrl\").\n-export([f/0]).\nf() -> ?FILE.\n"
        } else {
            "-module(main).\n-export([f/0]).\nf() -> ?FILE.\n"
        };
        let result = Connection::start().unwrap().request_parse(
            ParseRequest {
                options: vec![],
                file_id: FileId::from_raw(0),
                path: path.into(),
                format: Format::OffsetEtf,
                file_text: source.into(),
            },
            || (),
            &|file_id, include_type, name| {
                if file_id == FileId::from_raw(0)
                    && include_type == IncludeType::Normal
                    && name == "header.hrl"
                {
                    include_path.map(|resolved| {
                        (
                            resolved.into(),
                            FileId::from_raw(1),
                            "-record(r, {field}).\n".into(),
                        )
                    })
                } else {
                    None
                }
            },
        );
        assert!(
            result.errors.is_empty(),
            "native parse errors: {:?}",
            result.errors
        );
        from_bytes(result.ast.as_ref(), filter_stub)
            .expect("native AST must convert without losing filenames")
    }

    fn require_file(ast: &AST, expected_path: &str) {
        assert!(
            ast.forms.iter().any(|form| {
                matches!(form, ExternalForm::File(attr) if attr.file == StringId::from(expected_path))
            }),
            "missing file attribute {expected_path:?}; converted forms: {:?}",
            ast.forms
        );
    }

    #[test]
    fn native_request_filenames_survive_conversion() {
        for expected_path in [
            "/src/main.erl",
            "/src/café.erl",
            "/src/Ã©.erl",
            "/src/λ_🦀.erl",
        ] {
            for filter_stub in [false, true] {
                let ast = convert_native(expected_path, None, filter_stub);
                require_file(&ast, expected_path);
            }
        }
    }

    #[test]
    fn native_include_filenames_and_attribution_survive_conversion() {
        for expected_path in [
            "/include/header.hrl",
            "/include/café.hrl",
            "/include/Ã©.hrl",
            "/include/λ_🦀.hrl",
        ] {
            for filter_stub in [false, true] {
                let ast = convert_native("/src/main.erl", Some(expected_path), filter_stub);
                require_file(&ast, "/src/main.erl");
                require_file(&ast, expected_path);
                let mut current_file = None;
                let mut record_seen = false;
                for form in &ast.forms {
                    match form {
                        ExternalForm::File(attr) => current_file = Some(attr.file),
                        ExternalForm::ExternalRecDecl(record)
                            if record.name == StringId::from("r") =>
                        {
                            assert_eq_expected!(Some(StringId::from(expected_path)), current_file);
                            record_seen = true;
                        }
                        _ => (),
                    }
                }
                assert!(record_seen, "included record must survive conversion");
            }
        }
    }
}
