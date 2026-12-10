/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

use std::io::BufReader;
use std::io::BufWriter;
use std::io::Read;
use std::io::Write;
use std::mem;
use std::num::NonZeroU32;
use std::path::PathBuf;
use std::process::Child;
use std::process::ChildStdin;
use std::process::ChildStdout;
use std::process::Command;
use std::process::Stdio;
use std::sync::Arc;
use std::sync::LazyLock;
use std::sync::RwLock;
use std::time::Duration;

use anyhow::Context;
use anyhow::Result;
use anyhow::anyhow;
use anyhow::bail;
use byteorder::BigEndian;
use byteorder::ReadBytesExt;
use byteorder::WriteBytesExt;
use common_test::GroupDef;
use common_test::GroupError;
use common_test::Lenient;
use common_test::NotAList;
use common_test::NotATestDefinition;
pub use common_test::TestDef;
use crossbeam_channel::Receiver;
use crossbeam_channel::Sender;
use crossbeam_channel::bounded;
use crossbeam_channel::unbounded;
use eetf::Term;
use eetf::pattern;
use elp_base_db::FileId;
use elp_base_db::ModuleName;
use elp_project_model::otp::DEFAULT_PORT_LIMIT;
use elp_project_model::otp::configure_erl_env;
use elp_syntax::SmolStr;
use fxhash::FxHashMap;
use fxhash::FxHashSet;
use jod_thread::JoinHandle;
use parking_lot::Mutex;
use regex::Regex;
use stdx::JodChild;
use tempfile::Builder;
use tempfile::TempPath;
use text_size::TextRange;
use text_size::TextSize;

// @fb-only: mod meta_only;
// @fb-only: pub use meta_only::caf;
pub mod common_test;

use elp_base_db::in_flight;

pub static ESCRIPT: LazyLock<RwLock<String>> = LazyLock::new(|| {
    RwLock::new(std::env::var("ELP_ESCRIPT").unwrap_or_else(|_| "escript".to_string()))
});

/// Overrides the number of schedulers the erlang_service VM runs with.
const SCHEDULERS_ENV: &str = "ELP_ERLANG_SERVICE_SCHEDULERS";

/// Past about 16 schedulers the VM gets slower, not faster: requests contend
/// inside the VM for longer than they take to serve. On hosts with fewer CPUs
/// the emulator puts only as many schedulers online as there are CPUs.
const DEFAULT_SCHEDULERS: NonZeroU32 = NonZeroU32::new(16).expect("16 is not zero");

static SCHEDULERS: LazyLock<NonZeroU32> =
    LazyLock::new(|| parse_schedulers(std::env::var(SCHEDULERS_ENV).ok().as_deref()));

fn parse_schedulers(value: Option<&str>) -> NonZeroU32 {
    let Some(value) = value else {
        return DEFAULT_SCHEDULERS;
    };
    value.trim().parse().unwrap_or_else(|err| {
        log::warn!("Ignoring {SCHEDULERS_ENV}={value:?} ({err}), using {DEFAULT_SCHEDULERS}");
        DEFAULT_SCHEDULERS
    })
}

#[derive(Clone, Debug, Eq, PartialEq, Hash)]
pub enum DiagnosticLocation {
    Normal(TextRange),
    Included {
        file_attribute_location: TextRange, // Location of file_attribute for included file in the file compiled abstract forms
        error_path: PathBuf, // Path of the file containing the error. It could be via a deeply nested include
        error_location: TextRange, // Location of the error in the included file
    },
}

/// This struct ensures proper shutdown sequence
///
/// Struct fields are dropped in definition order, meaning we:
///   * first stop sending requests
///   * then stop accepting responses
///   * then shutdown the child process
///   * finally delete the executable
#[derive(Debug)]
struct SharedState {
    _writer_for_drop: JoinHandle,
    _reader_for_drop: JoinHandle,
    _child_for_drop: JodChild,
    _file_for_drop: Option<TempPath>,
}

#[derive(Clone, Debug)]
pub struct Connection {
    sender: Sender<Request>,
    _for_drop: Arc<SharedState>,
}

#[derive(Debug, Clone, Eq, PartialEq, Hash)]
pub enum CompileOption {
    Macros(Vec<eetf::Term>),
    ParseTransforms(Vec<eetf::Term>),
    ElpMetadata(eetf::Term),
}

impl From<CompileOption> for eetf::Term {
    fn from(val: CompileOption) -> Self {
        match val {
            CompileOption::Macros(macros) => {
                let macros = eetf::List::from(macros);
                eetf::Tuple::from(vec![eetf::Atom::from("macros").into(), macros.into()]).into()
            }
            CompileOption::ParseTransforms(transforms) => {
                let transforms = eetf::List::from(transforms);
                let parse_transforms = eetf::Atom::from("parse_transforms");
                eetf::Tuple::from(vec![parse_transforms.into(), transforms.into()]).into()
            }
            CompileOption::ElpMetadata(elp_metadata) => {
                let label = eetf::Atom::from("elp_metadata");
                eetf::Tuple::from(vec![label.into(), elp_metadata]).into()
            }
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Format {
    OffsetEtf,
    Text,
}

#[derive(Debug, Clone)]
pub struct ParseRequest {
    pub options: Vec<CompileOption>,
    pub file_id: FileId,
    pub path: PathBuf,
    pub format: Format,
    pub file_text: Arc<str>,
}

/// Source and options for a native EPP token scan.
#[derive(Debug, Clone)]
pub struct EppScanRequest {
    pub options: Vec<CompileOption>,
    pub file_id: FileId,
    pub path: PathBuf,
    pub file_text: Arc<str>,
}

/// One item in the native scan, before Erlang parsing or linting.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum EppScanItem {
    Tokens(Vec<EppToken>),
    Error(EppScanDiagnostic),
    Warning(EppScanDiagnostic),
    Eof,
}

/// Token category and value with the source location removed.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct EppToken {
    pub category: SmolStr,
    pub symbol: Option<EppTokenSymbol>,
}

/// Normalised token values as encoded by the Erlang service.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum EppTokenSymbol {
    Atom(SmolStr),
    Integer(SmolStr),
    Float(SmolStr),
    String(String),
}

/// A preprocessing error or warning, distinct from a token form.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct EppScanDiagnostic {
    pub module: SmolStr,
    pub reason: String,
}

/// Get docs via the EEP-48 standardised method from BEAM files.
/// Required for dependencies which store docs in the relevant chunk of
/// beam files which we can assume are up-to-date, e.g. OTP.
#[derive(Debug, Clone)]
pub struct DocRequest {
    /// The path of the source file: erlang_service resolves it to the
    /// appropriate BEAM file itself.
    pub src_path: PathBuf,
}

#[derive(Debug, Clone)]
pub struct CTInfoRequest {
    pub should_request_groups: bool,
    pub file_abstract_forms: Arc<Vec<u8>>,
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct ParseError {
    pub path: PathBuf,
    pub location: Option<DiagnosticLocation>,
    pub msg: String,
    pub code: String,
}

type RawNameArity = (String, u32);
type RawMarkdown = String;

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CTInfoResult {
    pub all: Term,
    pub groups: Term,
}

impl CTInfoResult {
    pub fn all(&self) -> Result<Lenient<FxHashSet<TestDef>, NotATestDefinition>, NotAList> {
        common_test::all(&self.all)
    }
    pub fn groups(&self) -> Result<Lenient<FxHashMap<SmolStr, GroupDef>, GroupError>, NotAList> {
        common_test::groups(&self.groups)
    }
}

#[derive(Debug)]
pub struct DocResult {
    pub module_doc: RawMarkdown,
    pub function_docs: FxHashMap<RawNameArity, RawMarkdown>,
    pub type_docs: FxHashMap<RawNameArity, RawMarkdown>,
}

type Request = (Tag, Vec<u8>, RequestType);

enum RequestType {
    Sender(Sender<Response>),
    CallbackReply(Id, ReplyStatus), // Original Id
    NoReply,
}

enum ReplyStatus {
    Ok,
    Err,
}

impl From<ReplyStatus> for u8 {
    fn from(value: ReplyStatus) -> Self {
        match value {
            ReplyStatus::Ok => 0,
            ReplyStatus::Err => 1,
        }
    }
}

pub(crate) type Tag = &'static [u8; 3];
type Id = u64;
type Payload = Vec<u8>;

#[derive(Debug)]
pub(crate) enum Response {
    Callback(Payload, Id),
    Ok(Payload),
    Err(Payload),
}

impl Response {
    fn new(status: u8, id: Id, payload: Vec<u8>) -> Result<Response> {
        match status {
            0 => Ok(Response::Ok(payload)),
            1 => Ok(Response::Err(payload)),
            2 => Ok(Response::Callback(payload, id)),
            n => Err(anyhow!("Got an unexpected response status: {n}")),
        }
    }

    pub(crate) fn decode_segments(
        self,
        mut f: impl FnMut(&[u8; 3], Vec<u8>) -> Result<()>,
    ) -> Result<()> {
        match self {
            Response::Ok(payload) => {
                let mut payload = &*payload;
                let mut tag = [0; 3];
                while let Ok(()) = payload.read_exact(&mut tag) {
                    let size = payload.read_u32::<BigEndian>().expect("malformed segment");
                    let mut buf = vec![0; size as usize];
                    payload.read_exact(&mut buf).expect("malformed segment");
                    f(&tag, buf)?
                }
                Ok(())
            }
            Response::Err(payload) => {
                let err = String::from_utf8_lossy(&payload);
                Err(anyhow!("erlang service failed with: {}", err))
            }
            Response::Callback(_, _) => panic!("unhandled callback response: {:?}", self),
        }
    }

    fn is_callback(&self) -> bool {
        match &self {
            Response::Callback(_, _) => true,
            _ => false,
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct ParseResult {
    pub ast: Arc<Vec<u8>>,
    pub errors: Vec<ParseError>,
    pub warnings: Vec<ParseError>,
}

impl ParseResult {
    pub fn error(error: ParseError) -> Self {
        Self {
            ast: Arc::default(),
            errors: vec![error],
            warnings: Vec::default(),
        }
    }

    pub fn is_ok(&self) -> bool {
        self.errors.is_empty()
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum IncludeType {
    Normal,
    Lib,
    Doc, // Search in same dir as file only
}
impl From<&str> for IncludeType {
    fn from(value: &str) -> Self {
        match value {
            "L" => IncludeType::Lib,
            "D" => IncludeType::Doc,
            _ => IncludeType::Normal,
        }
    }
}
pub type ResolveInclude<'a> = dyn Fn(IncludeType, &str) -> Option<String>;

impl Connection {
    pub fn start() -> Result<Connection> {
        // The erlang_service escript is embedded into the binary at compile
        // time via `env!("ELP_PARSE_SERVER_ESCRIPT_PATH")`. Both Cargo (via
        // build.rs `cargo:rustc-env=`) and Buck (via `env = {...}` in the
        // BUCK file) set the same env var to the artifact path, so we end
        // up with a single self-contained binary on either build system.
        fn get_erlang_service_path() -> Result<tempfile::TempPath> {
            let escript_src = include_bytes!(env!("ELP_PARSE_SERVER_ESCRIPT_PATH"));
            let mut escript = Builder::new().prefix("erlang_service").tempfile()?;
            escript.write_all(escript_src)?;
            Ok(escript.into_temp_path())
        }

        fn get_escript_path() -> Result<std::path::PathBuf> {
            Ok(PathBuf::from(ESCRIPT.read().unwrap().clone()))
        }

        let erlang_service_path = get_erlang_service_path()?;
        let escript_path = get_escript_path()?;

        let mut cmd = Command::new(&escript_path);
        cmd.arg(&erlang_service_path);

        configure_erl_env(&mut cmd, DEFAULT_PORT_LIMIT, Some(*SCHEDULERS));

        cmd.stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::inherit());

        let mut proc = cmd.spawn()?;

        let file_for_drop: Option<TempPath> = Some(erlang_service_path);

        let (sender, writer, reader) = stdio_transport(&mut proc);

        Ok(Connection {
            sender,
            _for_drop: Arc::new(SharedState {
                _file_for_drop: file_for_drop,
                _child_for_drop: JodChild(proc),
                _writer_for_drop: writer,
                _reader_for_drop: reader,
            }),
        })
    }

    pub(crate) fn request_reply(&self, tag: Tag, request: Vec<u8>, unwind: impl Fn()) -> Response {
        self.request_reply_handle(tag, request, unwind, |callback| {
            panic!("Got unexpected callback processing {tag:?}: {callback:?}");
        })
    }

    fn request_reply_handle(
        &self,
        tag: Tag,
        request: Vec<u8>,
        unwind: impl Fn(),
        handle_callback: impl Fn(Payload) -> Result<Vec<u8>>,
    ) -> Response {
        let (sender, receiver) = bounded::<Response>(0);
        let _in_flight =
            in_flight::begin(format!("erlang_service:{}", String::from_utf8_lossy(tag)));
        self.sender
            .send((tag, request, RequestType::Sender(sender)))
            .expect("failed sending request to parse server");

        // Every 100ms check if the db was cancelled by calling back to db.
        // If the query was cancelled the `unwind` callback will panic and
        // we'll abandon the computation. This is important to avoid blocking
        // the main loop for too long - cancellation is sent when updating the
        // db on user edits
        loop {
            match receiver.recv_timeout(Duration::from_millis(100)) {
                Ok(Response::Callback(payload, id)) => {
                    let callback_result = {
                        let _in_callback = in_flight::begin(format!(
                            "erlang_service:{}:in_callback",
                            String::from_utf8_lossy(tag)
                        ));
                        handle_callback(payload)
                    };
                    match callback_result {
                        Ok(buf) => {
                            let request =
                                (b"REP", buf, RequestType::CallbackReply(id, ReplyStatus::Ok));
                            self.sender.send(request).unwrap();
                        }
                        Err(err) => {
                            log::warn!("handle_callback gave err: {err}, for {id}");
                            // We must always reply, else the erlang side hangs
                            self.sender
                                .send((
                                    b"REP",
                                    Vec::new(),
                                    RequestType::CallbackReply(id, ReplyStatus::Err),
                                ))
                                .unwrap();
                        }
                    }
                }
                Ok(result) => {
                    return result;
                }
                Err(_) => unwind(),
            }
        }
    }

    pub fn request_parse(
        &self,
        request: ParseRequest,
        unwind: impl Fn(),
        resolve_include: &impl Fn(FileId, IncludeType, &str) -> Option<(String, FileId, Arc<str>)>,
    ) -> ParseResult {
        let path = request.path.clone();
        let tag = request.tag();
        let request = request.encode();
        let reply = self.request_reply_handle(tag, request, unwind, |request| {
            self.handle_request_parse_callback(request, resolve_include)
        });

        let mut ast = vec![];
        let mut warnings = vec![];
        let mut errors = vec![];

        reply
            .decode_segments(|tag, data| {
                match tag {
                    b"AST" => ast = data,
                    b"WAR" => warnings = data,
                    b"ERR" => errors = data,
                    _ => log::error!("unrecognised segment {tag:?}"),
                };
                Ok(())
            })
            .and_then(|()| {
                Ok(ParseResult {
                    ast: Arc::new(ast),
                    warnings: decode_errors(&warnings).context("decoding warnings")?,
                    errors: decode_errors(&errors).context("decoding errors")?,
                })
            })
            .unwrap_or_else(|error| {
                ParseResult::error(ParseError {
                    path,
                    location: None,
                    msg: format!("Could not parse, error: {error}"),
                    code: "L0002".to_string(),
                })
            })
    }

    /// Scan source with the selected Erlang service and its normal include callbacks.
    pub fn request_epp_scan(
        &self,
        request: EppScanRequest,
        unwind: impl Fn(),
        resolve_include: &impl Fn(FileId, IncludeType, &str) -> Option<(String, FileId, Arc<str>)>,
    ) -> Result<Vec<EppScanItem>> {
        let request = encode_source_request(
            request.options,
            request.file_id,
            request.path,
            request.file_text,
        );
        let reply = self.request_reply_handle(b"TOK", request, unwind, |request| {
            self.handle_request_parse_callback(request, resolve_include)
        });
        let mut scan = None;
        reply.decode_segments(|tag, data| {
            if tag != b"TOK" || scan.is_some() {
                bail!("unexpected EPP scan segment: {tag:?}");
            }
            scan = Some(Term::decode(&*data).context("decoding EPP scan result")?);
            Ok(())
        })?;
        let term = scan.context("EPP scan response had no TOK segment")?;
        let Term::List(items) = term else {
            bail!("expected EPP scan item list, got {term:?}");
        };
        items.elements.iter().map(decode_epp_scan_item).collect()
    }

    fn handle_request_parse_callback(
        &self,
        request: Payload,
        resolve_include: impl Fn(FileId, IncludeType, &str) -> Option<(String, FileId, Arc<str>)>,
    ) -> Result<Vec<u8>> {
        let mut buf = Vec::new();
        if !request.is_empty() {
            let string_val = decode_utf8_or_latin1(request);
            if let Some((resolved, file_id, contents)) =
                Self::do_resolve(&string_val, resolve_include)
            {
                buf.write_u32::<BigEndian>(resolved.len() as u32)?;
                buf.write_all(resolved.as_bytes())?;
                buf.write_u32::<BigEndian>(file_id.index())?;
                buf.write_u32::<BigEndian>(contents.len() as u32)?;
                buf.write_all(contents.as_bytes())?;
                Ok(buf)
            } else {
                bail!("handle_request_parse_callback: no file resolved")
            }
        } else {
            bail!("handle_request_parse_callback: empty server request")
        }
    }

    pub fn do_resolve(
        string_val: &str,
        resolve_include: impl Fn(FileId, IncludeType, &str) -> Option<(String, FileId, Arc<str>)>,
    ) -> Option<(String, FileId, Arc<str>)> {
        static RE: LazyLock<Regex> = LazyLock::new(|| Regex::new("([^:]+):([^:]+):(.+)").unwrap());

        let captures = RE.captures(string_val)?;
        if captures.len() > 3 {
            let file_id_str = &captures[1];
            let normal_or_lib = &captures[2];
            let path = &captures[3];
            let file_id = FileId::from_raw(file_id_str.parse::<u32>().ok()?);
            resolve_include(file_id, normal_or_lib.into(), path)
        } else {
            None
        }
    }

    pub fn request_doc(&self, request: DocRequest, unwind: impl Fn()) -> Result<DocResult, String> {
        static FUNCTION_DOC_REGEX: LazyLock<Regex> = LazyLock::new(|| {
            Regex::new(r"^(?P<name>\S+) (?P<arity>\d+) (?P<doc>(?s).*)$").unwrap()
        });
        static TYPE_DOC_REGEX: LazyLock<Regex> = LazyLock::new(|| {
            Regex::new(r"^(?P<name>\S+) (?P<arity>\d+) (?P<doc>(?s).*)$").unwrap()
        });

        let tag = request.tag();
        let encoded = request.clone().encode();
        let reply = self.request_reply(tag, encoded, unwind);

        let mut function_docs = FxHashMap::default();
        let mut type_docs = FxHashMap::default();
        let mut module_doc = String::new();

        reply
            .decode_segments(|segment, data| {
                match segment {
                    b"MDC" => module_doc = String::from_utf8(data)?,
                    b"FDC" => {
                        let text = decode_utf8_or_latin1(data);
                        if let Some(caps) = FUNCTION_DOC_REGEX.captures(&text) {
                            let name = caps.name("name").unwrap().as_str().to_string();
                            let arity = caps.name("arity").unwrap().as_str().parse::<u32>()?;
                            let doc = caps.name("doc").unwrap().as_str().to_string();
                            function_docs.insert((name, arity), doc);
                        } else {
                            log::error!("Could not capture in FUNCTION_DOC: {text}");
                        }
                    }
                    b"TDC" => {
                        let text = decode_utf8_or_latin1(data);
                        if let Some(caps) = TYPE_DOC_REGEX.captures(&text) {
                            let name = caps.name("name").unwrap().as_str().to_string();
                            let arity = caps.name("arity").unwrap().as_str().parse::<u32>()?;
                            let doc = caps.name("doc").unwrap().as_str().to_string();
                            type_docs.insert((name, arity), doc);
                        } else {
                            log::error!("Could not capture in TYPE_DOC: {text}");
                        }
                    }
                    _ => log::error!("Unrecognised segment: {segment:?}"),
                };
                Ok(())
            })
            .map(|()| DocResult {
                module_doc,
                function_docs,
                type_docs,
            })
            .map_err(|error| {
                log::error!("Erlang service crashed for: {request:?}, error: {error:?}");
                format!("Erlang service crash when trying to load docs: {request:?}")
            })
    }

    pub fn ct_info(
        &self,
        module: Option<&ModuleName>,
        request: CTInfoRequest,
        unwind: impl Fn(),
    ) -> Result<CTInfoResult, String> {
        let tag = request.tag();
        let request = request.encode();
        let reply = self.request_reply(tag, request, unwind);

        let mut all = vec![];
        let mut groups = vec![];

        reply
            .decode_segments(|segment, data| {
                match segment {
                    b"ALL" => all = data,
                    b"GRP" => groups = data,
                    _ => log::error!("Unrecognised segment: {segment:?}"),
                };
                Ok(())
            })
            .and_then(|()| {
                Ok(CTInfoResult {
                    all: Term::decode(&*all)?,
                    groups: Term::decode(&*groups)?,
                })
            })
            .map_err(|error| {
                log::warn!("Failed to fetch CT Info for {module:?}: {error:?}");
                format!("Failed to fetch CT Info for {module:?}")
            })
    }

    pub fn add_code_path(&self, paths: Vec<PathBuf>) {
        let mut buf = Vec::new();
        for path in paths {
            let path = path.to_str().expect("non UTF8 path encountered");
            buf.write_u32::<BigEndian>(path.len() as u32)
                .expect("buf write failed");
            buf.write_all(path.as_bytes()).expect("buf write failed");
        }
        let request = (b"ACP", buf, RequestType::NoReply);
        self.sender.send(request).unwrap();
    }
}

fn stdio_transport(proc: &mut Child) -> (Sender<Request>, JoinHandle, JoinHandle) {
    let instream = BufWriter::new(proc.stdin.take().unwrap());
    let mut outstream = BufReader::new(proc.stdout.take().unwrap());

    let inflight = Arc::new(Mutex::new(FxHashMap::default()));

    let (writer_sender, writer_receiver) = unbounded::<Request>();
    let writer = jod_thread::spawn({
        let inflight = inflight.clone();
        move || match writer_run(writer_receiver, instream, inflight) {
            Result::Ok(()) => {}
            Err(err) => log::error!("writer failed with {err}"),
        }
    });

    let reader = jod_thread::spawn({
        move || match reader_run(&mut outstream, inflight) {
            Result::Ok(()) => {}
            Err(err) => {
                let mut buf = vec![0; 512];
                let _ = outstream.read(&mut buf);
                let remaining = String::from_utf8_lossy(&buf);
                log::error!("reader failed with {err:?}\nremaining data:\n\n{remaining}");
            }
        }
    });

    (writer_sender, writer, reader)
}

fn reader_run(
    outstream: &mut BufReader<ChildStdout>,
    inflight: Arc<Mutex<FxHashMap<Id, Sender<Response>>>>,
) -> Result<()> {
    loop {
        let size = outstream.read_u32::<BigEndian>()? as usize;
        let id = outstream.read_u64::<BigEndian>()?;
        let status = outstream.read_u8()?;
        let mut payload = vec![0; size - mem::size_of::<u64>() - mem::size_of::<u8>()];
        outstream.read_exact(&mut payload)?;
        if payload == b"EXT" {
            log::info!("Reader terminating");
            return Ok(());
        }
        let response = Response::new(status, id, payload)?;
        let sender = if response.is_callback() {
            // Do not remove entry from inflight db
            inflight.lock().get(&id).cloned()
        } else {
            // Finished, remove entry from inflight
            inflight.lock().remove(&id)
        };
        if let Err(err) = sender.expect("unexpected callback id").send(response) {
            log::info!("Got response {id}, but request was canceled: {err}");
        };
    }
}

fn writer_run(
    receiver: Receiver<Request>,
    mut instream: BufWriter<ChildStdin>,
    inflight: Arc<Mutex<FxHashMap<Id, Sender<Response>>>>,
) -> Result<()> {
    let mut counter = 0;
    receiver
        .into_iter()
        .try_for_each(|(tag, request, sender)| {
            let (id, reply_status) = match sender {
                RequestType::Sender(sender) => {
                    counter += 1;
                    inflight.lock().insert(counter, sender);
                    (counter, None)
                }
                RequestType::CallbackReply(original_id, status) => (original_id, Some(status)),
                RequestType::NoReply => (counter, None),
            };
            let status_len = if reply_status.is_some() { 1 } else { 0 };
            let len = tag.len() + mem::size_of::<u64>() + status_len + request.len();
            let mut header = Vec::new();
            header.write_u32::<BigEndian>(len.try_into().expect("message too large"))?;
            header.write_all(tag)?;
            header.write_u64::<BigEndian>(id)?;
            if let Some(status) = reply_status {
                header.write_u8(status.into())?;
            }
            if cfg!(windows) {
                write_escaped(&mut instream, &header)?;
                write_escaped(&mut instream, &request)?;
            } else {
                instream.write_all(&header)?;
                instream.write_all(&request)?;
            }
            instream.flush()
        })?;
    Ok(())
}

/// ASCII DLE (Data Link Escape), the escape byte for the messages sent to the
/// Erlang service on Windows, where OTP releases before 30 turn every `\r`
/// that a port reads from stdin into `\n` (erlang/otp#10258).
/// `erlang_service_server` undoes the escaping.
const DLE: u8 = 0x10;

/// Writes `bytes` with each `\r` and [`DLE`] byte replaced by [`DLE`]
/// followed by the byte XOR `0x20`, so that no `\r` is written.
fn write_escaped(out: &mut impl Write, bytes: &[u8]) -> std::io::Result<()> {
    let mut rest = bytes;
    while let Some(pos) = rest.iter().position(|&b| b == b'\r' || b == DLE) {
        out.write_all(&rest[..pos])?;
        out.write_all(&[DLE, rest[pos] ^ 0x20])?;
        rest = &rest[pos + 1..];
    }
    out.write_all(rest)
}

fn decode_utf8_or_latin1(data: Vec<u8>) -> String {
    String::from_utf8(data).unwrap_or_else(|err| {
        log::warn!("Failed UTF-8 conversion in FUNCTION_DOC: {err}");
        // Fall back to lossy latin1 loading of files.
        // This should only affect files from yaws, and
        // possibly OTP that are latin1 encoded.
        let contents = err.into_bytes();
        contents.into_iter().map(|byte| byte as char).collect()
    })
}

fn decode_errors(buf: &[u8]) -> Result<Vec<ParseError>> {
    if buf.is_empty() {
        return Ok(vec![]);
    }

    // the upstream pattern::Str does not match Term::ByteList which is what we get
    #[derive(Debug, Clone)]
    pub struct Str;
    impl<'a> pattern::Pattern<'a> for Str {
        type Output = String;
        fn try_match(&self, input: &'a eetf::Term) -> pattern::Result<'a, Self::Output> {
            match input {
                eetf::Term::ByteList(eetf::ByteList { bytes })
                | eetf::Term::Binary(eetf::Binary { bytes }) => std::str::from_utf8(bytes)
                    .map(ToString::to_string)
                    .map_err(|_| self.unmatched(input)),
                eetf::Term::List(_) => pattern::Str(pattern::Unicode)
                    .try_match(input)
                    .map_err(|_| self.unmatched(input)),
                _ => Err(self.unmatched(input)),
            }
        }
    }

    eetf::Term::decode(buf)?
        .as_match(pattern::VarList((
            Str, // path
            Str, // error path
            pattern::Or((
                (pattern::U32, pattern::U32), // Normal location
                pattern::FixList(((pattern::U32, pattern::U32), (pattern::U32, pattern::U32))), // Location in include file
                "none",
            )),
            Str, // message
            Str, // code
        )))
        .map_err(|err| anyhow!("Failed to decode errors: {:?}", err))
        .map(|res| {
            res.into_iter()
                .map(|(path, error_path, position, msg, code)| ParseError {
                    path: path.into(),
                    location: match position {
                        pattern::Union3::A((a, b)) => Some(DiagnosticLocation::Normal(
                            safe_textrange(a.into(), b.into()),
                        )),
                        pattern::Union3::B(((a, b), (c, d))) => {
                            Some(DiagnosticLocation::Included {
                                file_attribute_location: safe_textrange(a.into(), b.into()),
                                error_path: error_path.into(),
                                error_location: safe_textrange(c.into(), d.into()),
                            })
                        }
                        pattern::Union3::C(_) => None,
                    },
                    msg,
                    code,
                })
                .collect()
        })
}

fn safe_textrange(start: TextSize, end: TextSize) -> TextRange {
    if start <= end {
        TextRange::new(start, end)
    } else {
        log::warn!("Bad diagnostic range from erlang_service: ({start:?},{end:?})");
        TextRange::new(end, start)
    }
}

impl ParseRequest {
    fn tag(&self) -> Tag {
        match self.format {
            Format::OffsetEtf => b"COM",
            Format::Text => b"TXT",
        }
    }

    fn encode(self) -> Vec<u8> {
        encode_source_request(self.options, self.file_id, self.path, self.file_text)
    }
}

fn encode_source_request(
    options: Vec<CompileOption>,
    file_id: FileId,
    path: PathBuf,
    file_text: Arc<str>,
) -> Vec<u8> {
    let options = options.into_iter().map(Into::into).collect::<Vec<Term>>();
    let list = eetf::List::from(vec![
        path_into_list(path).into(),
        eetf::Term::FixInteger(eetf::FixInteger {
            value: file_id.index() as i32,
        }),
        eetf::List::from(options).into(),
    ]);
    let mut buf = Vec::new();
    // We first pass a length-preceded text buffer, then the options.
    buf.write_u32::<BigEndian>(file_text.len() as u32)
        .expect("buf write failed");
    buf.write_all(file_text.as_bytes())
        .expect("buf write failed");
    eetf::Term::from(list).encode(&mut buf).unwrap();
    buf
}

fn decode_epp_scan_item(term: &Term) -> Result<EppScanItem> {
    match term {
        Term::Atom(atom) if atom.name == "eof" => Ok(EppScanItem::Eof),
        Term::Tuple(tuple) => match tuple.elements.as_slice() {
            [Term::Atom(tag), Term::List(tokens)] if tag.name == "tokens" => {
                let tokens = tokens
                    .elements
                    .iter()
                    .map(decode_epp_token)
                    .collect::<Result<Vec<_>>>()?;
                Ok(EppScanItem::Tokens(tokens))
            }
            [Term::Atom(tag), module, reason] if tag.name == "error" || tag.name == "warning" => {
                let diagnostic = EppScanDiagnostic {
                    module: epp_binary_string(module)?.into(),
                    reason: epp_binary_string(reason)?.to_owned(),
                };
                if tag.name == "error" {
                    Ok(EppScanItem::Error(diagnostic))
                } else {
                    Ok(EppScanItem::Warning(diagnostic))
                }
            }
            _ => bail!("unexpected EPP scan item: {term:?}"),
        },
        _ => bail!("unexpected EPP scan item: {term:?}"),
    }
}

fn decode_epp_token(term: &Term) -> Result<EppToken> {
    let Term::Tuple(tuple) = term else {
        bail!("expected EPP token pair, got {term:?}");
    };
    let [category, symbol] = tuple.elements.as_slice() else {
        bail!("expected EPP token pair, got {term:?}");
    };
    let symbol = match symbol {
        Term::Atom(atom) if atom.name == "none" => None,
        Term::Tuple(tuple) => {
            let [Term::Atom(kind), value] = tuple.elements.as_slice() else {
                bail!("expected EPP token symbol, got {tuple:?}");
            };
            let value = epp_binary_string(value)?;
            Some(match kind.name.as_str() {
                "atom" => EppTokenSymbol::Atom(value.into()),
                "integer" => EppTokenSymbol::Integer(value.into()),
                "float" => EppTokenSymbol::Float(value.into()),
                "string" => EppTokenSymbol::String(value.to_owned()),
                _ => bail!("unexpected EPP token symbol kind: {}", kind.name),
            })
        }
        _ => bail!("expected EPP token symbol, got {symbol:?}"),
    };
    Ok(EppToken {
        category: epp_binary_string(category)?.into(),
        symbol,
    })
}

fn epp_binary_string(term: &Term) -> Result<&str> {
    let Term::Binary(binary) = term else {
        bail!("expected EPP binary string, got {term:?}");
    };
    std::str::from_utf8(&binary.bytes).context("EPP scan returned non-UTF-8 text")
}

impl DocRequest {
    fn tag(&self) -> Tag {
        b"DCP"
    }

    fn encode(self) -> Vec<u8> {
        let list = eetf::List::from(vec![path_into_list(self.src_path).into()]);
        let mut buf = Vec::new();
        eetf::Term::from(list).encode(&mut buf).unwrap();
        buf
    }
}

impl CTInfoRequest {
    fn tag(&self) -> Tag {
        b"CTI"
    }

    fn encode(self) -> Vec<u8> {
        let should_request_groups = match self.should_request_groups {
            true => eetf::Atom::from("true").into(),
            false => eetf::Atom::from("false").into(),
        };
        let list = eetf::List::from(vec![should_request_groups]);
        let mut buf = Vec::new();
        // We first pass the length-preceded abstract forms, then the options.
        buf.write_u32::<BigEndian>(self.file_abstract_forms.len() as u32)
            .expect("buf write failed");
        buf.write_all(&self.file_abstract_forms)
            .expect("buf write failed");
        eetf::Term::from(list).encode(&mut buf).unwrap();
        buf
    }
}

#[cfg(unix)]
fn path_into_list(path: PathBuf) -> eetf::ByteList {
    use std::os::unix::prelude::OsStringExt;
    eetf::ByteList {
        bytes: path.into_os_string().into_vec(),
    }
}

#[cfg(windows)]
fn path_into_list(path: PathBuf) -> eetf::ByteList {
    use std::os::windows::ffi::OsStrExt;
    eetf::ByteList {
        bytes: String::from_utf16_lossy(&path.as_os_str().encode_wide().collect::<Vec<u16>>())
            .into_bytes(),
    }
}

#[cfg(test)]
mod tests {
    use std::fs;
    use std::str;
    use std::sync::LazyLock;

    use elp_base_db::AbsPathBuf;
    use elp_base_db::assert_eq_expected;
    use expect_test::ExpectFile;
    use expect_test::expect;
    use expect_test::expect_file;
    #[cfg(not(buck_build))]
    use paths::Utf8PathBuf;

    use super::*;

    #[test]
    fn large_crlf_request_is_reassembled() {
        static CONNECTION: LazyLock<Connection> = LazyLock::new(|| Connection::start().unwrap());
        let line = format!("%{}\r\n", "x".repeat(1_022));
        let mut source = String::from("-module(large_request).\r\n");
        source.push_str(&line.repeat(2_048));
        let response = CONNECTION.request_parse(
            ParseRequest {
                options: vec![],
                file_id: FileId::from_raw(0),
                path: "large_request.erl".into(),
                format: Format::Text,
                file_text: source.into(),
            },
            || (),
            &|_, _, _| None,
        );
        assert!(response.errors.is_empty(), "{:?}", response.errors);
        assert!(
            !response.ast.is_empty(),
            "large request should produce an AST"
        );
    }

    #[test]
    fn write_escaped_leaves_no_carriage_return() {
        let mut out = Vec::new();
        write_escaped(&mut out, b"a\r\nb\x10c").unwrap();
        assert_eq_expected!(b"a\x10\x2d\nb\x10\x30c".as_slice(), out.as_slice());
    }

    #[cfg(buck_build)]
    fn get_fixtures_dir() -> AbsPathBuf {
        // Use buck_resources for Buck builds (works with remote execution)
        // The resource points to the filegroup output root, which contains
        // the fixtures/ directory preserving the original path structure
        let resource_path =
            buck_resources::get("whatsapp/elp/crates/erlang_service/fixtures").unwrap();
        let fixtures_path = resource_path.join("fixtures");
        let canonical = dunce::canonicalize(&fixtures_path).unwrap_or_else(|_| {
            panic!(
                "Failed to canonicalize fixtures path: {}",
                fixtures_path.display()
            )
        });
        AbsPathBuf::assert_utf8(canonical)
    }

    #[cfg(not(buck_build))]
    fn get_fixtures_dir() -> AbsPathBuf {
        // Compile-time for Cargo
        AbsPathBuf::assert(Utf8PathBuf::from(env!("CARGO_MANIFEST_DIR"))).join("fixtures")
    }

    macro_rules! fixture_file {
        ($filename:expr) => {
            expect_file![get_fixtures_dir().join($filename)]
        };
    }

    #[test]
    fn otp29_malformed_function_list_entries() {
        expect_module(
            "otp29_malformed_function_lists.erl".into(),
            fixture_file!("otp29_malformed_function_lists.expected"),
        );
        expect_module(
            "otp29_valid_inline.erl".into(),
            fixture_file!("otp29_valid_inline.expected"),
        );
    }

    #[test]
    fn otp29_macros_accept_fun_types_and_expressions() {
        expect_module(
            "otp29_macro_fun_arguments.erl".into(),
            fixture_file!("otp29_macro_fun_arguments.expected"),
        );
    }

    #[test]
    fn otp29_record_info_counts_as_record_use() {
        expect_module(
            "otp29_record_info.erl".into(),
            fixture_file!("otp29_record_info.expected"),
        );
    }

    #[test]
    fn otp29_singleton_type_variables_in_union_are_errors() {
        expect_module(
            "otp29_union_singleton_typevars.erl".into(),
            fixture_file!("otp29_union_singleton_typevars.expected"),
        );
    }

    #[test]
    fn otp29_rejects_malformed_number_boundaries() {
        expect_module(
            "otp29_malformed_number_boundaries.erl".into(),
            fixture_file!("otp29_malformed_number_boundaries.expected"),
        );
        expect_module(
            "otp29_valid_number_boundaries.erl".into(),
            fixture_file!("otp29_valid_number_boundaries.expected"),
        );
    }

    #[test]
    fn otp29_rejects_unqualified_capture_of_imported_function() {
        expect_module(
            "otp29_imported_fun_capture.erl".into(),
            fixture_file!("otp29_imported_fun_capture.expected"),
        );
    }

    #[test]
    fn regular_module() {
        expect_module("regular.erl".into(), fixture_file!("regular.expected"));
    }

    #[test]
    fn unsupported_extension() {
        expect_module_filtered_error(
            "unsupported_extension.yrl".into(),
            fixture_file!("unsupported_extension.expected"),
        );
    }

    #[test]
    fn structured_comment() {
        expect_module(
            "structured_comment.erl".into(),
            fixture_file!("structured_comment.expected"),
        );
    }

    #[test]
    fn errors() {
        expect_module("error.erl".into(), fixture_file!("error.expected"));

        expect_module(
            "misplaced_comment_error.erl".into(),
            fixture_file!("misplaced_comment_error.expected"),
        );
    }

    #[test]
    fn warnings() {
        expect_module(
            "error_attr.erl".into(),
            fixture_file!("error_attr.expected"),
        );
    }

    #[test]
    fn unused_record() {
        expect_module(
            "unused_record.erl".into(),
            fixture_file!("unused_record.expected"),
        );
    }

    #[test]
    fn unused_record_in_header() {
        expect_module(
            "unused_record_in_header.hrl".into(),
            fixture_file!("unused_record_in_header.expected"),
        );
    }

    #[test]
    fn latin1_binary() {
        expect_module(
            "latin1_binary.erl".into(),
            fixture_file!("latin1_binary.expected"),
        );
    }

    #[test]
    fn truncated_character() {
        expect_module(
            "truncated_character.erl".into(),
            fixture_file!("truncated_character.expected"),
        );
    }

    #[test]
    fn truncated_integer() {
        expect_module(
            "truncated_integer.erl".into(),
            fixture_file!("truncated_integer.expected"),
        );
    }

    #[test]
    fn maybe_unused_var() {
        expect_module(
            "maybe_unused_var.erl".into(),
            fixture_file!("maybe_unused_var.expected"),
        );
    }

    #[test]
    fn dyn_pattern() {
        expect_module(
            "dyn_pattern.erl".into(),
            fixture_file!("dyn_pattern.expected"),
        );
    }

    #[test]
    fn based_float() {
        expect_module(
            "based_float.erl".into(),
            fixture_file!("based_float.expected"),
        );
    }

    #[test]
    fn ct_info() {
        expect_ct_info(
            "ct_info_SUITE.erl".into(),
            fixture_file!("ct_info_SUITE.expected"),
        );
    }

    #[test]
    fn ct_info_exception() {
        expect_ct_info(
            "ct_info_exception_SUITE.erl".into(),
            fixture_file!("ct_info_exception_SUITE.expected"),
        );
    }

    #[test]
    fn ct_info_incomplete() {
        expect_ct_info(
            "ct_info_incomplete_SUITE.erl".into(),
            fixture_file!("ct_info_incomplete_SUITE.expected"),
        );
    }

    #[test]
    fn ct_info_dynamic_all() {
        expect_ct_info(
            "ct_info_dynamic_SUITE.erl".into(),
            fixture_file!("ct_info_dynamic_SUITE.expected"),
        );
    }

    #[test]
    fn ct_info_infinite_loop() {
        expect_ct_info(
            "ct_info_infinite_loop_SUITE.erl".into(),
            fixture_file!("ct_info_infinite_loop_SUITE.expected"),
        );
    }

    #[test]
    fn doc_attributes_stripped() {
        expect_module(
            "doc_attributes_stripped.erl".into(),
            fixture_file!("doc_attributes_stripped.expected"),
        );
    }

    #[test]
    fn lager_transform_skipped() {
        expect_module(
            "lager_logging.erl".into(),
            fixture_file!("lager_logging.expected"),
        );
    }

    #[test]
    fn function_arity_counts_empty_compound_arguments() {
        expect_module(
            "function_arity.erl".into(),
            fixture_file!("function_arity.expected"),
        );
    }

    fn expect_module_with_opts(path: PathBuf, expected: ExpectFile, options: Vec<CompileOption>) {
        static CONN: LazyLock<Connection> = LazyLock::new(|| Connection::start().unwrap());

        let actual_path = get_fixtures_dir().join(path.to_string_lossy().as_ref());
        let file_text = Arc::from(
            fs::read_to_string(&actual_path).expect("Should have been able to read the file"),
        );
        let request = ParseRequest {
            options,
            file_id: FileId::from_raw(0),
            path,
            file_text,
            format: Format::Text,
        };
        let response = CONN.request_parse(request, || (), &|_, _, _| None);
        let ast = str::from_utf8(&response.ast).unwrap();
        let actual = format!(
            "AST\n{}\n\nWARNINGS\n{:#?}\n\nERRORS\n{:#?}\n",
            ast, response.warnings, response.errors
        );
        expected.assert_eq(&actual);
    }

    fn expect_module(path: PathBuf, expected: ExpectFile) {
        expect_module_with_opts(path, expected, vec![]);
    }

    fn expect_module_filtered_error(path: PathBuf, expected: ExpectFile) {
        static CONN: LazyLock<Connection> = LazyLock::new(|| Connection::start().unwrap());

        let actual_path = get_fixtures_dir().join(path.to_string_lossy().as_ref());
        let file_text = Arc::from(
            fs::read_to_string(&actual_path).expect("Should have been able to read the file"),
        );
        let request = ParseRequest {
            options: vec![],
            file_id: FileId::from_raw(0),
            path,
            file_text,
            format: Format::Text,
        };
        let response = CONN.request_parse(request, || (), &|_, _, _| None);
        let ast = str::from_utf8(&response.ast).unwrap();
        let errors = &response
            .errors
            .iter()
            .map(|e| {
                let mut e = e.clone();
                e.msg = "*removed*".to_string();
                e
            })
            .collect::<Vec<ParseError>>();
        let actual = format!(
            "AST\n{}\n\nWARNINGS\n{:#?}\n\nERRORS\n{:#?}\n",
            ast, response.warnings, errors
        );
        expected.assert_eq(&actual);
    }

    fn expect_ct_info(path: PathBuf, expected: ExpectFile) {
        static CONN: LazyLock<Connection> = LazyLock::new(|| Connection::start().unwrap());

        let file_id = FileId::from_raw(0);
        let actual_path = get_fixtures_dir().join(path.to_string_lossy().as_ref());
        let file_text = Arc::from(
            fs::read_to_string(&actual_path).expect("Should have been able to read the file"),
        );
        let name = ModuleName::new(&path.file_stem().unwrap().to_string_lossy());
        let req = ParseRequest {
            options: vec![],
            file_id,
            path,
            format: Format::OffsetEtf,
            file_text,
        };
        let module_ast = CONN.request_parse(req, || (), &|_, _, _| None);
        let request = CTInfoRequest {
            should_request_groups: true,
            file_abstract_forms: module_ast.ast.clone(),
        };
        let actual = match CONN.ct_info(Some(&name), request, || ()) {
            Ok(response) => {
                format!(
                    "CT_INFO_ALL\n{}\n\nCT_INFO_GROUPS\n{}",
                    response.all, response.groups
                )
            }
            Err(err) => err.to_string(),
        };
        expected.assert_eq(&actual);
    }

    fn unicode_list(text: &str) -> Term {
        eetf::List::from(
            text.chars()
                .map(|c| eetf::FixInteger::from(c as i32).into())
                .collect::<Vec<_>>(),
        )
        .into()
    }

    fn byte_list(text: &str) -> Term {
        eetf::ByteList::from(text).into()
    }

    fn range(start: i32, end: i32) -> Term {
        eetf::Tuple::from(vec![
            eetf::FixInteger::from(start).into(),
            eetf::FixInteger::from(end).into(),
        ])
        .into()
    }

    fn decode_diagnostic(strings: [Term; 4], location: Term) -> Result<Vec<ParseError>> {
        let [path, error_path, msg, code] = strings;
        let term: Term = eetf::List::from(vec![
            eetf::Tuple::from(vec![path, error_path, location, msg, code]).into(),
        ])
        .into();
        let mut buf = Vec::new();
        term.encode(&mut buf).unwrap();
        decode_errors(&buf)
    }

    #[test]
    fn unicode_diagnostic_strings_and_normal_location() {
        let actual = decode_diagnostic(
            [
                unicode_list("/src/λ_🦀.erl"),
                byte_list("ignored"),
                unicode_list("diagnostic λ 🦀"),
                unicode_list("L1260"),
            ],
            range(12, 4),
        )
        .unwrap();
        let expected = vec![ParseError {
            path: "/src/λ_🦀.erl".into(),
            location: Some(DiagnosticLocation::Normal(TextRange::new(
                4.into(),
                12.into(),
            ))),
            msg: "diagnostic λ 🦀".into(),
            code: "L1260".into(),
        }];
        assert_eq_expected!(expected, actual);
    }

    #[test]
    fn unicode_diagnostic_included_file_location() {
        let actual = decode_diagnostic(
            [
                unicode_list("/src/λ.erl"),
                unicode_list("/include/🦀.hrl"),
                byte_list("Issue in included file"),
                byte_list("L1260"),
            ],
            eetf::List::from(vec![range(30, 10), range(9, 2)]).into(),
        )
        .unwrap();
        let expected = vec![ParseError {
            path: "/src/λ.erl".into(),
            location: Some(DiagnosticLocation::Included {
                file_attribute_location: TextRange::new(10.into(), 30.into()),
                error_path: "/include/🦀.hrl".into(),
                error_location: TextRange::new(2.into(), 9.into()),
            }),
            msg: "Issue in included file".into(),
            code: "L1260".into(),
        }];
        assert_eq_expected!(expected, actual);
    }

    #[test]
    fn unicode_diagnostic_scalar_boundaries_and_empty_list() {
        for expected_text in [
            "",
            "\0\u{7f}\u{80}\u{ff}\u{100}\u{d7ff}\u{e000}\u{ffff}\u{10000}\u{10ffff}",
        ] {
            let actual = decode_diagnostic(
                [
                    byte_list("test.erl"),
                    byte_list("ignored"),
                    unicode_list(expected_text),
                    byte_list("L1260"),
                ],
                eetf::Atom::from("none").into(),
            )
            .unwrap();
            assert_eq_expected!(expected_text, actual[0].msg);
            assert_eq_expected!(None, actual[0].location);
        }
        let big_scalar: Term =
            eetf::List::from(vec![eetf::BigInteger::from(0x1f980_u32).into()]).into();
        let actual = decode_diagnostic(
            [
                byte_list("test.erl"),
                byte_list("ignored"),
                big_scalar,
                byte_list("L1260"),
            ],
            eetf::Atom::from("none").into(),
        )
        .unwrap();
        assert_eq_expected!("🦀", actual[0].msg);
    }

    #[test]
    fn unicode_diagnostic_byte_list_compatibility() {
        for expected_text in ["", "ASCII", "é λ 🦀"] {
            let actual = decode_diagnostic(
                [
                    byte_list("test.erl"),
                    byte_list("ignored"),
                    byte_list(expected_text),
                    byte_list("L1260"),
                ],
                eetf::Atom::from("none").into(),
            )
            .unwrap();
            assert_eq_expected!(expected_text, actual[0].msg);
        }
    }

    #[test]
    fn unicode_diagnostic_rejects_invalid_strings_in_every_field() {
        let invalid_scalars = [-1, 0xd800, 0xdfff, 0x110000, i32::MAX];
        let mut invalid = invalid_scalars
            .into_iter()
            .map(|value| eetf::List::from(vec![eetf::FixInteger::from(value).into()]).into())
            .collect::<Vec<Term>>();
        invalid.extend([
            eetf::List::from(vec![eetf::BigInteger::from(u64::MAX).into()]).into(),
            eetf::List::from(vec![eetf::BigInteger::from(-1_i64).into()]).into(),
            eetf::List::from(vec![eetf::Atom::from("bad").into()]).into(),
            eetf::List::from(vec![eetf::Float::try_from(65.0_f64).unwrap().into()]).into(),
            eetf::List::from(vec![unicode_list("nested")]).into(),
            eetf::ImproperList::from((
                vec![eetf::FixInteger::from(65).into()],
                eetf::Atom::from("tail").into(),
            ))
            .into(),
            eetf::Atom::from("not_a_string").into(),
            eetf::Binary::from(vec![0xff]).into(),
            eetf::Binary::from(vec![0xc0, 0x80]).into(),
            eetf::Binary::from(vec![0xe2, 0x82]).into(),
            eetf::Binary::from(vec![0xed, 0xa0, 0x80]).into(),
            eetf::ByteList::from(vec![0xff]).into(),
            eetf::ByteList::from(vec![0xc0, 0x80]).into(),
            eetf::ByteList::from(vec![0xe2, 0x82]).into(),
        ]);
        for bad in invalid {
            for field in 0..4 {
                let mut strings = [
                    byte_list("test.erl"),
                    byte_list("ignored"),
                    byte_list("message"),
                    byte_list("L1260"),
                ];
                strings[field] = bad.clone();
                let error = decode_diagnostic(strings, range(0, 1)).unwrap_err();
                assert!(
                    error.to_string().starts_with("Failed to decode errors:"),
                    "field {field}: {bad:?}: {error}"
                );
            }
        }
    }

    #[test]
    fn native_unicode_file_diagnostics_preserve_parse_result() {
        let connection = Connection::start().unwrap();
        for expected_filename in ["virtual.erl", "λ_🦀.erl"] {
            let source = format!(
                "-module(unicode_diagnostics).\n-file(\"{expected_filename}\", 1).\n-warning(\"native warning\").\n"
            );
            let warning_start = source.find("warning").unwrap() as u32;
            let warning_end = warning_start + "warning".len() as u32;
            let response = connection.request_parse(
                ParseRequest {
                    options: vec![],
                    file_id: FileId::from_raw(0),
                    path: "unicode_diagnostics.erl".into(),
                    format: Format::OffsetEtf,
                    file_text: source.into(),
                },
                || (),
                &|_, _, _| None,
            );
            assert!(
                response.errors.is_empty(),
                "{expected_filename}: {:?}",
                response.errors
            );
            assert!(
                !response.ast.is_empty(),
                "{expected_filename}: parse result must retain its AST"
            );
            Term::decode(response.ast.as_slice()).expect("native AST must remain valid ETF");
            assert_eq_expected!(2, response.warnings.len());
            let warning = &response.warnings[1];
            assert_eq_expected!("unicode_diagnostics.erl", warning.path.to_str().unwrap());
            assert_eq_expected!("E1523", warning.code);
            assert_eq_expected!("-warning(\"native warning\").", warning.msg);
            let Some(DiagnosticLocation::Included {
                error_path,
                error_location,
                ..
            }) = &warning.location
            else {
                panic!("{expected_filename}: expected included FILE location: {warning:?}");
            };
            assert_eq_expected!(expected_filename, error_path.to_str().unwrap());
            let expected_range = TextRange::new(warning_start.into(), warning_end.into());
            assert_eq_expected!(&expected_range, error_location);
        }
    }

    #[test]
    fn native_unicode_atom_diagnostic_preserves_parse_result() {
        let connection = Connection::start().unwrap();
        let response = connection.request_parse(
            ParseRequest {
                options: vec![],
                file_id: FileId::from_raw(0),
                path: "unicode_atom.erl".into(),
                format: Format::OffsetEtf,
                file_text: "-module(unicode_atom).\n'λ_🦀'() -> ok.\n".into(),
            },
            || (),
            &|_, _, _| None,
        );
        assert!(response.errors.is_empty(), "{:?}", response.errors);
        assert!(!response.ast.is_empty(), "parse result must retain its AST");
        Term::decode(response.ast.as_slice()).expect("native AST must remain valid ETF");
        assert_eq_expected!(1, response.warnings.len());
        let warning = &response.warnings[0];
        assert_eq_expected!("unicode_atom.erl", warning.path.to_str().unwrap());
        assert_eq_expected!("L1230", warning.code);
        assert_eq_expected!("function 'λ_🦀'/0 is unused", warning.msg);
        assert!(matches!(
            warning.location,
            Some(DiagnosticLocation::Normal(_))
        ));
    }

    fn native_latin1_atom_diagnostics(name: &str) -> ParseResult {
        Connection::start().unwrap().request_parse(
            ParseRequest {
                options: vec![],
                file_id: FileId::from_raw(0),
                path: "latin1_atom.erl".into(),
                format: Format::OffsetEtf,
                file_text: format!("-module(latin1_atom).\n'{name}'() -> ok.\n").into(),
            },
            || (),
            &|_, _, _| None,
        )
    }

    #[test]
    fn native_latin1_atom_diagnostic_preserves_parse_result() {
        let response = native_latin1_atom_diagnostics("café");
        assert!(response.errors.is_empty(), "{:?}", response.errors);
        assert!(!response.ast.is_empty(), "parse result must retain its AST");
        Term::decode(response.ast.as_slice()).expect("native AST must remain valid ETF");
        assert_eq_expected!(1, response.warnings.len());
        assert_eq_expected!("L1230", response.warnings[0].code);
        assert_eq_expected!("function café/0 is unused", response.warnings[0].msg);
    }

    #[test]
    fn native_latin1_atom_diagnostic_does_not_reinterpret_utf8_looking_bytes() {
        let response = native_latin1_atom_diagnostics("Ã©");
        assert!(response.errors.is_empty(), "{:?}", response.errors);
        assert!(!response.ast.is_empty(), "parse result must retain its AST");
        Term::decode(response.ast.as_slice()).expect("native AST must remain valid ETF");
        assert_eq_expected!(1, response.warnings.len());
        assert_eq_expected!("L1230", response.warnings[0].code);
        assert_eq_expected!("function 'Ã©'/0 is unused", response.warnings[0].msg);
    }

    #[test]
    fn unicode_diagnostic_utf8_binary_fields() {
        for expected_text in ["binary", "", "é λ 🦀", "Ã©"] {
            let strings = std::array::from_fn(|_| {
                eetf::Binary::from(expected_text.as_bytes().to_vec()).into()
            });
            let actual = decode_diagnostic(
                strings,
                eetf::List::from(vec![range(1, 2), range(3, 4)]).into(),
            )
            .unwrap();
            let expected = vec![ParseError {
                path: expected_text.into(),
                location: Some(DiagnosticLocation::Included {
                    file_attribute_location: TextRange::new(1.into(), 2.into()),
                    error_path: expected_text.into(),
                    error_location: TextRange::new(3.into(), 4.into()),
                }),
                msg: expected_text.into(),
                code: expected_text.into(),
            }];
            assert_eq_expected!(expected, actual);
        }
    }

    #[test]
    fn native_latin1_file_diagnostics_preserve_filename() {
        let connection = Connection::start().unwrap();
        for expected_filename in ["café.erl", "Ã©.erl"] {
            let source = format!(
                "-module(latin1_file).\n-file(\"{expected_filename}\", 1).\n-warning(\"native warning\").\n"
            );
            let response = connection.request_parse(
                ParseRequest {
                    options: vec![],
                    file_id: FileId::from_raw(0),
                    path: "latin1_file.erl".into(),
                    format: Format::OffsetEtf,
                    file_text: source.into(),
                },
                || (),
                &|_, _, _| None,
            );
            assert!(response.errors.is_empty(), "{:?}", response.errors);
            assert!(!response.ast.is_empty(), "parse result must retain its AST");
            Term::decode(response.ast.as_slice()).expect("native AST must remain valid ETF");
            assert_eq_expected!(2, response.warnings.len());
            let warning = &response.warnings[1];
            assert_eq_expected!("E1523", warning.code);
            assert_eq_expected!("-warning(\"native warning\").", warning.msg);
            let Some(DiagnosticLocation::Included { error_path, .. }) = &warning.location else {
                panic!("expected included FILE location: {warning:?}");
            };
            assert_eq_expected!(expected_filename, error_path.to_str().unwrap());
        }
    }

    #[test]
    fn native_unicode_request_paths_preserve_filename() {
        let connection = Connection::start().unwrap();
        for expected_path in [
            "/src/plain.erl",
            "/src/café.erl",
            "/src/Ã©.erl",
            "/src/λ_🦀.erl",
        ] {
            for format in [Format::OffsetEtf, Format::Text] {
                let response = connection.request_parse(
                    ParseRequest {
                        options: vec![],
                        file_id: FileId::from_raw(0),
                        path: expected_path.into(),
                        format,
                        file_text: "-module(path_probe).\n-warning(\"native warning\").\n".into(),
                    },
                    || (),
                    &|_, _, _| None,
                );
                assert!(response.errors.is_empty(), "{:?}", response.errors);
                assert!(!response.ast.is_empty(), "parse result must retain its AST");
                assert_eq_expected!(1, response.warnings.len());
                let warning = &response.warnings[0];
                assert_eq_expected!(expected_path, warning.path.to_str().unwrap());
                assert_eq_expected!("E1523", warning.code);
                assert_eq_expected!("-warning(\"native warning\").", warning.msg);
                assert!(matches!(
                    warning.location,
                    Some(DiagnosticLocation::Normal(_))
                ));
            }
        }
    }

    #[test]
    fn native_unicode_include_paths_preserve_filenames() {
        let connection = Connection::start().unwrap();
        for (expected_path, expected_include_name, expected_header_path) in [
            ("/src/plain.erl", "header.hrl", "/include/café.hrl"),
            ("/src/café.erl", "café.hrl", "/include/café.hrl"),
            ("/src/Ã©.erl", "header.hrl", "/include/Ã©.hrl"),
            ("/src/λ_🦀.erl", "λ_🦀.hrl", "/include/λ_🦀.hrl"),
        ] {
            for format in [Format::OffsetEtf, Format::Text] {
                let response = connection.request_parse(
                    ParseRequest {
                        options: vec![],
                        file_id: FileId::from_raw(0),
                        path: expected_path.into(),
                        format,
                        file_text: format!(
                            "-module(path_probe).\n-include(\"{expected_include_name}\").\n"
                        )
                        .into(),
                    },
                    || (),
                    &|file_id, include_type, name| {
                        (file_id == FileId::from_raw(0)
                            && include_type == IncludeType::Normal
                            && name == expected_include_name)
                            .then(|| {
                                (
                                    expected_header_path.into(),
                                    FileId::from_raw(1),
                                    "-warning(\"header warning\").\n".into(),
                                )
                            })
                    },
                );
                assert!(response.errors.is_empty(), "{:?}", response.errors);
                assert!(!response.ast.is_empty(), "parse result must retain its AST");
                assert_eq_expected!(2, response.warnings.len());
                for warning in &response.warnings {
                    assert_eq_expected!(expected_path, warning.path.to_str().unwrap());
                }
                let warning = &response.warnings[1];
                assert_eq_expected!("E1523", warning.code);
                assert_eq_expected!("-warning(\"header warning\").", warning.msg);
                let Some(DiagnosticLocation::Included {
                    error_path,
                    error_location,
                    file_attribute_location,
                }) = &warning.location
                else {
                    panic!("expected included-file location: {warning:?}");
                };
                assert_eq_expected!(expected_header_path, error_path.to_str().unwrap());
                let expected_range = TextRange::new(1.into(), 8.into());
                assert_eq_expected!(&expected_range, error_location);
                assert_eq!(
                    Some(DiagnosticLocation::Normal(*file_attribute_location)),
                    response.warnings[0].location,
                    "the wrapper and included warning must refer to the same include site"
                );
            }
        }
    }

    #[test]
    fn native_unicode_lib_and_doc_include_names() {
        let connection = Connection::start().unwrap();
        for (expected_name, expected_type, directive, contents) in [
            (
                "λ_🦀.hrl",
                IncludeType::Lib,
                "-include_lib(\"λ_🦀.hrl\").",
                "-warning(\"header warning\").\n",
            ),
            (
                "λ_🦀.md",
                IncludeType::Doc,
                "-moduledoc {file, \"λ_🦀.md\"}.",
                "# Unicode documentation\n",
            ),
        ] {
            let callback_seen = std::cell::Cell::new(false);
            let response = connection.request_parse(
                ParseRequest {
                    options: vec![],
                    file_id: FileId::from_raw(0),
                    path: "/src/λ_🦀.erl".into(),
                    format: Format::OffsetEtf,
                    file_text: format!("-module(path_probe).\n{directive}\n").into(),
                },
                || (),
                &|file_id, include_type, name| {
                    (file_id == FileId::from_raw(0)
                        && include_type == expected_type
                        && name == expected_name)
                        .then(|| {
                            callback_seen.set(true);
                            (
                                format!("/include/{expected_name}"),
                                FileId::from_raw(1),
                                contents.into(),
                            )
                        })
                },
            );
            assert!(
                callback_seen.get(),
                "expected Unicode include callback: {:?}",
                response.errors
            );
            assert!(response.errors.is_empty(), "{:?}", response.errors);
            assert!(!response.ast.is_empty(), "parse result must retain its AST");
            Term::decode(response.ast.as_slice()).expect("native AST must remain valid ETF");
        }
    }

    #[test]
    fn test_safe_textrange() {
        expect![[r#"
            0..5
        "#]]
        .assert_debug_eq(&safe_textrange(0.into(), 5.into()));
        expect![[r#"
            2..5
        "#]]
        .assert_debug_eq(&safe_textrange(5.into(), 2.into()));
    }

    #[test]
    fn schedulers_default_when_unset() {
        assert_eq_expected!(DEFAULT_SCHEDULERS, parse_schedulers(None));
    }

    #[test]
    fn schedulers_from_the_environment() {
        assert_eq_expected!(NonZeroU32::new(8), Some(parse_schedulers(Some("8"))));
        assert_eq_expected!(NonZeroU32::new(32), Some(parse_schedulers(Some(" 32 "))));
    }

    #[test]
    fn schedulers_ignore_invalid_values() {
        assert_eq_expected!(DEFAULT_SCHEDULERS, parse_schedulers(Some("0")));
        assert_eq_expected!(DEFAULT_SCHEDULERS, parse_schedulers(Some("-4")));
        assert_eq_expected!(DEFAULT_SCHEDULERS, parse_schedulers(Some("many")));
        assert_eq_expected!(DEFAULT_SCHEDULERS, parse_schedulers(Some("")));
    }
}
