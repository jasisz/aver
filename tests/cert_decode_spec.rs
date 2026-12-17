//! Integration tests for the in-kernel certificate profile decoder
//! (`aver-cert/assets/wall/current/CertDecode.lean`).
//!
//! The main test is a decoder differential: for every certkit fixture the Lean
//! kernel decoder (`CertDecode.decode…`, checked by `rfl`) agrees, TERM FOR
//! TERM, with the Python byte-level oracle (`tools/certkit/decode_ref.py`) on
//! the section walk, exports, imports and carrier — and, for every function the
//! producer planned, additionally with the export index and carrier the
//! producer declared in `Plans.lean` and the manifest. It compiles each
//! fixture, emits a Lean witness pinning a test-only whole-file section walk
//! built from `CertDecode.readU`, `decodeExports`, `decodeImports` and
//! `decodeCarrier` to the oracle values, and lets `lake env lean` be the
//! verdict — a divergence is a kernel `rfl` failure with a full repro, never a
//! string compare (the lesson from the v1 substring checker). No instruction
//! is decoded: the checker binds a planned function's code entry by
//! re-encoding its plan and comparing the bytes
//! (`AcceptedArtifactCore.boundFunction`).
//!
//! The certkit fixtures are all pure (no import section), so the import-section
//! decode path (`decImportVec`, a non-zero function-index base) is exercised by
//! an extra effectful module the test itself writes and compiles: its
//! `Console.print` lowers to a real import, and the test asserts the decoded
//! import list is non-empty so this coverage cannot silently regress.
//!
//! A second test performs a mutation suite on real bytes: a flip in a
//! decoder-skipped section leaves the decode unchanged, an export relabel
//! changes the export map, and an overlong LEB, a truncated code section and a
//! declared section size that disagrees with its content all decode to `none`
//! (never a garbage success).
//!
//! Gated behind `wasm` (the wasm-gc backend) and skipped when `lake` or
//! `python3` is unavailable, mirroring `cert_verify_spec.rs`.
#![cfg(feature = "wasm")]

#[path = "support/aver_cmd.rs"]
mod aver_cmd;
#[path = "support/lean_required.rs"]
mod lean_required;

use aver_cmd::aver_command;

#[path = "support/scratch_dir.rs"]
mod scratch_dir;

use scratch_dir::{ScratchDir, temp_dir};
use std::path::{Path, PathBuf};
use std::process::Command;

const FIXTURES: &[&str] = &[
    "certprobe",
    "certprobe2",
    "certkit_ops",
    "certkit_zoo",
    "certempty",
];

/// Full S1 transition corpus. Keep this explicit so adding a certkit fixture
/// requires consciously extending the Rust-splice ↔ kernel-decode regression.
const S1_FIXTURES: &[&str] = &[
    "arity3",
    "bitwise",
    "bool_window",
    "bridge_body_calls",
    "cell_at",
    "cert_goals",
    "certempty",
    "certkit_ops",
    "certkit_zoo",
    "certprobe",
    "certprobe2",
    "chainsum",
    "clockrange",
    "compose",
    "f64verbatim",
    "intcompare",
    "intdispatchgen",
    "intminmax",
    "letnamed",
    "manytypes",
    "mappass",
    "meter",
    "mutual",
    "mutual3",
    "offsetrec",
    "opteval",
    "person",
    "rangepred",
    "recdecline",
    "recgen",
    "recordcompute",
    "refinedsum",
    "signalgauge",
    "strdispatch",
    "stringconcat",
    "stringeq",
    "treecompare",
    "tupleproj",
    "vectorpass",
    "verbatimgen",
    "verbatimwiden",
    "widenedmatch",
    "wordarith",
    "wordcarrier",
    "wordleaves",
];

/// Differential-only views stay in the test witness instead of enlarging the
/// checker-owned decoder API. They still reduce in Lean's kernel against the
/// production primitives, so an oracle mismatch remains an `rfl` failure.
const TEST_HELPERS: &str = r#"
namespace CertDecodeTest

def walkIds : Nat → Nat → Nat → Option (List Nat)
  | 0, _, _ => none
  | fuel + 1, n, len =>
      if len == 0 then some [] else
        let id := n &&& 0xff
        let n1 := n >>> 8
        match CertDecode.readU n1 (len - 1) with
        | none => none
        | some (size, n2, len2) =>
            match walkIds fuel (n2 >>> (8 * size)) (len2 - size) with
            | none => none
            | some tail => some (id :: tail)

def scanDefined (n len defIdx : Nat) : Option (List CertDecode.StringHost.Op) :=
  match CertDecode.StringHost.bodyLocs n len with
  | none => none
  | some locs =>
      match locs[defIdx]? with
      | none => none
      | some (_, bodyN, bodyLen) =>
          CertDecode.StringHost.scan (bodyLen + 1) bodyN bodyLen

end CertDecodeTest
"#;

// ---- environment ---------------------------------------------------------

fn lake_available() -> bool {
    lean_required::lake_available()
}

fn python_available() -> bool {
    lean_required::tool_available("python3")
}

/// Copy the decoder prelude sources into a fresh temp dir and `lake build` them
/// (the witnesses import the resulting `.olean`s).
fn build_prelude() -> ScratchDir {
    let repo = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
    let src = repo.join("aver-cert/assets/wall/current");
    let dst = temp_dir("cdec-prelude");
    std::fs::create_dir_all(&dst).unwrap();
    for f in [
        "CertPrelude.lean",
        "CertDecode.lean",
        "CertPreludeSanity.lean",
        "lean-toolchain",
    ] {
        std::fs::copy(src.join(f), dst.join(f)).unwrap();
    }
    // The wall lakefile also lists the acceptance-side roots; this package only
    // carries the decoder prelude, so it gets its own minimal lakefile.
    std::fs::write(
        dst.join("lakefile.lean"),
        "import Lake\nopen Lake DSL\n\npackage «certprelude» where\n  version := v!\"0.1.0\"\n\n@[default_target]\nlean_lib «CertPrelude» where\n  srcDir := \".\"\n  roots := #[`CertPrelude, `CertPreludeSanity, `CertDecode]\n",
    )
    .unwrap();
    let o = Command::new("lake")
        .arg("build")
        .current_dir(&dst)
        .output()
        .expect("lake build runs");
    assert!(
        o.status.success(),
        "lake build of the decoder prelude failed:\n{}{}",
        String::from_utf8_lossy(&o.stdout),
        String::from_utf8_lossy(&o.stderr)
    );
    dst
}

/// The module a `--certify` build writes: the bytes a certificate decodes.
fn compile_wasm_at(repo: &Path, av_path: &Path, name: &str, out: &Path) -> Vec<u8> {
    let c = aver_command()
        .current_dir(repo)
        .arg("compile")
        .arg(av_path)
        .arg("--target")
        .arg("wasm-gc")
        .arg("--certify")
        .arg("-o")
        .arg(out)
        .output()
        .expect("aver compile runs");
    assert!(
        c.status.success(),
        "compile {name} failed:\n{}",
        String::from_utf8_lossy(&c.stderr)
    );
    std::fs::read(out.join(format!("{name}.wasm"))).unwrap()
}

/// What the producer declared for one module: its bytes, its public manifest
/// and its `Plans.lean`. The producer is untrusted, so every fact read from
/// here is an ORACLE the kernel decode is compared against, never an input
/// to it.
struct Produced {
    bytes: Vec<u8>,
    manifest: serde_json::Value,
    plans_lean: String,
}

/// Compile a fixture with `--certify` into its own directory and read back the
/// bytes, the manifest and `Plans.lean` the producer emitted for it.
fn compile_certified(repo: &Path, av_path: &Path, name: &str, out: &Path) -> Produced {
    let dir = out.join(format!("{name}-certified"));
    let c = aver_command()
        .current_dir(repo)
        .arg("compile")
        .arg(av_path)
        .arg("--target")
        .arg("wasm-gc")
        .arg("--certify")
        .arg("--examples")
        .arg("-o")
        .arg(&dir)
        .output()
        .expect("aver compile --certify runs");
    assert!(
        c.status.success(),
        "compile --certify {name} failed:\n{}",
        String::from_utf8_lossy(&c.stderr)
    );
    let bytes = std::fs::read(dir.join(format!("{name}.wasm"))).unwrap();
    let manifest = serde_json::from_slice(
        &std::fs::read(dir.join("cert").join("cert-manifest.json")).expect("cert-manifest.json"),
    )
    .expect("cert-manifest.json parses");
    let plans_lean =
        std::fs::read_to_string(dir.join("cert").join("Plans.lean")).expect("Plans.lean");
    Produced {
        bytes,
        manifest,
        plans_lean,
    }
}

/// The producer's `fnPlans` entries as `(name, claimed, function index)`,
/// read from the `⟨"name", claimed, funcIdx, group, plan⟩` lines of
/// `Plans.lean`.
fn planned_entries(plans_lean: &str) -> Vec<(String, bool, u32)> {
    let Some(at) = plans_lean.find("def fnPlans : List FnEntry :=") else {
        return Vec::new();
    };
    plans_lean[at..]
        .split('⟨')
        .skip(1)
        .map(|entry| {
            let fields: Vec<&str> = entry.split(',').map(str::trim).collect();
            let name = fields[0].trim_matches('"').to_string();
            let claimed = fields[1] == "true";
            let func_idx = fields[2]
                .parse::<u32>()
                .unwrap_or_else(|_| panic!("fnPlans entry index: {entry}"));
            (name, claimed, func_idx)
        })
        .collect()
}

/// The manifest's `stringHostRoles` as the kernel's `List (Nat × Role)` literal.
fn string_host_roles_lit(roles: &serde_json::Value) -> String {
    format!(
        "[{}]",
        roles
            .as_array()
            .expect("stringHostRoles is an array")
            .iter()
            .map(|entry| {
                let index = entry["function_index"].as_u64().unwrap();
                let role = match entry["role"].as_str().unwrap() {
                    "stringEq" => ".eq",
                    "stringConcat" => ".concat",
                    other => panic!("unknown string host role {other}"),
                };
                format!("({index}, {role})")
            })
            .collect::<Vec<_>>()
            .join(", ")
    )
}

/// Independent oracle for a name-bound helper role: the function index
/// `wasmparser` reads for the function export `name`, or `None`.
fn wasmparser_export_index(bytes: &[u8], name: &str) -> Option<u32> {
    for payload in wasmparser::Parser::new(0).parse_all(bytes) {
        if let Ok(wasmparser::Payload::ExportSection(reader)) = payload {
            for export in reader {
                let export = export.expect("export parses");
                if export.name == name && export.kind == wasmparser::ExternalKind::Func {
                    return Some(export.index);
                }
            }
        }
    }
    None
}

/// An effectful module the test writes itself: `Console.print` lowers to a real
/// wasm import, so this is the one module in the differential whose import
/// section is non-empty and whose function-index base is non-zero.
const IMPORTS_FIXTURE_NAME: &str = "certimports";
const IMPORTS_FIXTURE_SRC: &str = r#"module CertImports
    intent =
        "Import-section witness for the certificate decoder differential."
    exposes [double]
    effects [Console]

fn double(x: Int) -> Int
    ? "Doubles an integer."
    x + x

verify double
    double(2) => 4
    double(-3) => -6

fn main()
    ! [Console.print]
    Console.print("{double(21)}")
"#;

/// The Python byte-level decoder oracle for a module.
fn oracle_json(repo: &Path, wasm: &Path) -> serde_json::Value {
    let o = Command::new("python3")
        .current_dir(repo)
        .arg("tools/certkit/decode_ref.py")
        .arg("json")
        .arg(wasm)
        .output()
        .expect("decode_ref.py runs");
    assert!(
        o.status.success(),
        "decode_ref.py failed:\n{}",
        String::from_utf8_lossy(&o.stderr)
    );
    serde_json::from_slice(&o.stdout).expect("decode_ref.py emits json")
}

// ---- Lean witness helpers ------------------------------------------------

fn hex_le(bytes: &[u8]) -> String {
    let mut s = String::with_capacity(bytes.len() * 2);
    for b in bytes.iter().rev() {
        s.push_str(&format!("{b:02x}"));
    }
    s
}

fn lean_str(s: &str) -> String {
    let mut out = String::from("\"");
    for ch in s.chars() {
        match ch {
            '"' => out.push_str("\\\""),
            '\\' => out.push_str("\\\\"),
            _ => out.push(ch),
        }
    }
    out.push('"');
    out
}

fn exports_lit(exports: &serde_json::Value) -> String {
    let items: Vec<String> = exports
        .as_array()
        .unwrap()
        .iter()
        .map(|e| {
            let name = e[0].as_str().unwrap();
            let idx = e[1].as_u64().unwrap();
            format!("({}, {})", lean_str(name), idx)
        })
        .collect();
    format!("[{}]", items.join(", "))
}

fn imports_lit(imports: &serde_json::Value) -> String {
    let items: Vec<String> = imports
        .as_array()
        .unwrap()
        .iter()
        .map(|e| {
            format!(
                "({}, {})",
                lean_str(e[0].as_str().unwrap()),
                lean_str(e[1].as_str().unwrap())
            )
        })
        .collect();
    format!("[{}]", items.join(", "))
}

/// Run `lake env lean` on a witness source in the prebuilt prelude dir. Returns
/// (clean, combined-output). A divergence surfaces as a kernel error here.
fn run_lean(prelude: &Path, src: &str) -> (bool, String) {
    let file = prelude.join("DecodeWitness.lean");
    std::fs::write(&file, src).unwrap();
    let o = Command::new("lake")
        .arg("env")
        .arg("lean")
        .arg("DecodeWitness.lean")
        .current_dir(prelude)
        .output()
        .expect("lake env lean runs");
    let combined = format!(
        "{}{}",
        String::from_utf8_lossy(&o.stdout),
        String::from_utf8_lossy(&o.stderr)
    );
    let _ = std::fs::remove_file(&file);
    let clean = o.status.success() && !combined.contains("error");
    (clean, combined)
}

fn option_nat(value: Option<u32>) -> String {
    value
        .map(|value| format!("some {value}"))
        .unwrap_or_else(|| "none".to_string())
}

/// Independent oracle for the Int-carrier struct index: `wasmparser` walks the
/// type section and reports the FIRST struct with three fields whose first
/// storage type is `i64` and whose third is `i32` — the same shape
/// `CertDecode.TypeEntry.isCarrier` recognises, written against a different
/// parser. `None` means the module carries no such struct at all.
fn wasmparser_carrier_index(bytes: &[u8]) -> Option<u32> {
    use wasmparser::{CompositeInnerType, Parser, Payload, StorageType, ValType};
    let mut type_idx = 0u32;
    for payload in Parser::new(0).parse_all(bytes) {
        let Ok(Payload::TypeSection(reader)) = payload else {
            continue;
        };
        for group in reader {
            for sub in group.expect("type rec group parses").into_types() {
                if let CompositeInnerType::Struct(s) = &sub.composite_type.inner {
                    let fields = &s.fields;
                    if fields.len() == 3
                        && matches!(fields[0].element_type, StorageType::Val(ValType::I64))
                        && matches!(fields[2].element_type, StorageType::Val(ValType::I32))
                    {
                        return Some(type_idx);
                    }
                }
                type_idx += 1;
            }
        }
    }
    None
}

// ---- S3 host-role differential ----------------------------------------

/// The name-bound helper roles (`box`, `toIndex`, `cmp`), the carrierless
/// proof and the carrier state the kernel decodes, pinned on every certkit
/// fixture plus json.av and hello.av to an independent `wasmparser` oracle,
/// and cross-checked against the host-role table the producer declared. Kept
/// permanently so either side changing requires an explicit, corpus-wide
/// parity decision. (`add`/`mul`/`sub`/`eq`/`divmod` are not decoded from
/// bytes at all: they are declared and confirmed against a synthesized helper
/// template, which the guard-iso and tamper suites cover.)
#[test]
fn s3_kernel_role_decoders_match_independent_oracles_on_full_corpus() {
    if !lake_available() {
        eprintln!("skipping S3 role-table differential: `lake` not available");
        return;
    }

    let repo = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
    let prelude = build_prelude();
    let out = temp_dir("cdec-s3-role-differential");
    std::fs::create_dir_all(&out).unwrap();
    let mut corpus = S1_FIXTURES
        .iter()
        .map(|name| {
            (
                (*name).to_string(),
                repo.join(format!("tools/certkit/fixtures/{name}.av")),
            )
        })
        .collect::<Vec<_>>();
    corpus.push(("json".to_string(), repo.join("examples/data/json.av")));
    // `hello.av` touches no `Int`, so the compiler emits neither the carrier
    // struct nor the box helper. It is this corpus's only byte-provably
    // CARRIERLESS module and the only one that exercises the `some none` arm of
    // the three-state carrier decode against a real artifact.
    corpus.push(("hello".to_string(), repo.join("examples/core/hello.av")));

    let actual_fixture_names = std::fs::read_dir(repo.join("tools/certkit/fixtures"))
        .unwrap()
        .filter_map(Result::ok)
        .filter_map(|entry| {
            let path = entry.path();
            (path.extension().and_then(|ext| ext.to_str()) == Some("av"))
                .then(|| path.file_stem().unwrap().to_string_lossy().to_string())
        })
        .collect::<std::collections::BTreeSet<_>>();
    let declared_fixture_names = S1_FIXTURES
        .iter()
        .map(|name| (*name).to_string())
        .collect::<std::collections::BTreeSet<_>>();
    assert_eq!(
        declared_fixture_names, actual_fixture_names,
        "S3 differential corpus must contain every certkit .av fixture"
    );

    let mut checked = 0usize;
    let mut carrierless_seen = 0usize;
    for (name, av_path) in corpus {
        let produced = compile_certified(&repo, &av_path, &name, &out);
        let bytes = produced.bytes;
        // The independent oracle: the export `wasmparser` reads for each
        // helper name the kernel binds its role by.
        let box_idx = wasmparser_export_index(&bytes, "__rt_aint_from_i64");
        let to_index_idx = wasmparser_export_index(&bytes, "__aint_to_index");
        let cmp_idx = wasmparser_export_index(&bytes, "__aint_cmp");
        // The producer's declaration must name the same helpers (a carrierless
        // module declares the null table).
        let table = &produced.manifest["hostRoleTable"];
        if box_idx.is_some() {
            for (role, oracle) in [
                ("box", box_idx),
                ("toIndex", to_index_idx),
                ("cmp", cmp_idx),
            ] {
                assert_eq!(
                    table[role].as_u64(),
                    oracle.map(u64::from),
                    "{name}: the producer declared `{role}` away from its named export"
                );
            }
        } else {
            assert!(
                table.is_null(),
                "{name}: a module without the box helper must declare the null table"
            );
        }
        let helper_absent = if box_idx.is_some() { "false" } else { "true" };
        // The carrier STATE, from an independent oracle: `wasmparser` reads the
        // type section and reports the first struct shaped `{i64, _, i32}`. The
        // kernel's `carrierState` must agree on both arms, and its collapsed
        // reading `decodeCarrier` must agree on the present arm alone — the
        // difference between the two is exactly what makes a carrierless module
        // certifiable rather than merely unpinnable.
        let carrier = wasmparser_carrier_index(&bytes);
        let carrier_state = match carrier {
            Some(idx) => format!("some (some {idx})"),
            None => "some none".to_string(),
        };
        let src = format!(
            "import CertDecode\nopen CertPrelude\nset_option maxRecDepth 200000\n\n\
             def bytesN : Nat := 0x{}\n\
             def bytesLen : Nat := {}\n\n\
             example : CertDecode.AddSub.boxIdx bytesN bytesLen = {} := rfl\n\
             example : CertDecode.AddSub.toIndexIdx bytesN bytesLen = {} := rfl\n\
             example : CertDecode.AddSub.cmpIdx bytesN bytesLen = {} := rfl\n\
             example : CertDecode.AddSub.carrierHelperAbsent bytesN bytesLen = {} := rfl\n\
             example : CertDecode.decodeCarrier bytesN bytesLen = {} := rfl\n\
             example : CertDecode.carrierState bytesN bytesLen = {} := rfl\n",
            hex_le(&bytes),
            bytes.len(),
            option_nat(box_idx),
            option_nat(to_index_idx),
            option_nat(cmp_idx),
            helper_absent,
            option_nat(carrier),
            carrier_state,
        );
        let (ok, report) = run_lean(&prelude, &src);
        assert!(
            ok,
            "S3 oracle/kernel role-table differential DIVERGED on `{name}`:\n{report}"
        );
        if carrier.is_none() {
            carrierless_seen += 1;
        }
        checked += 1;
    }
    assert_eq!(checked, S1_FIXTURES.len() + 2);
    assert!(
        carrierless_seen > 0,
        "the S3 corpus must keep at least one byte-provably carrierless module, \
         or the `some none` arm of the carrier state goes unexercised"
    );
    eprintln!(
        "S3 role-table differential PASS: {checked} modules \
         (all certkit fixtures + json.av + hello.av), {carrierless_seen} carrierless"
    );
}

/// F5 differential: one decode-once equality per module pins the entire
/// ordered string-role list the kernel decodes to the list the producer's
/// independent Rust classifier declared (`stringHostRoles`), on every certkit
/// fixture plus json.av (the explicit stringeq fixture is in that set).
#[test]
fn f5_kernel_string_roles_match_producer_classifier_on_full_corpus() {
    if !lake_available() {
        eprintln!("skipping F5 string-role differential: `lake` not available");
        return;
    }

    let repo = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
    let prelude = build_prelude();
    let out = temp_dir("cdec-f5-role-differential");
    std::fs::create_dir_all(&out).unwrap();
    let mut corpus = S1_FIXTURES
        .iter()
        .map(|name| {
            (
                (*name).to_string(),
                repo.join(format!("tools/certkit/fixtures/{name}.av")),
            )
        })
        .collect::<Vec<_>>();
    corpus.push(("json".to_string(), repo.join("examples/data/json.av")));

    let actual_fixture_names = std::fs::read_dir(repo.join("tools/certkit/fixtures"))
        .unwrap()
        .filter_map(Result::ok)
        .filter_map(|entry| {
            let path = entry.path();
            (path.extension().and_then(|ext| ext.to_str()) == Some("av"))
                .then(|| path.file_stem().unwrap().to_string_lossy().to_string())
        })
        .collect::<std::collections::BTreeSet<_>>();
    let declared_fixture_names = S1_FIXTURES
        .iter()
        .map(|name| (*name).to_string())
        .collect::<std::collections::BTreeSet<_>>();
    assert_eq!(declared_fixture_names, actual_fixture_names);
    assert!(declared_fixture_names.contains("stringeq"));

    let mut checked = 0usize;
    for (name, av_path) in corpus {
        let produced = compile_certified(&repo, &av_path, &name, &out);
        let bytes = produced.bytes;
        let roles = &produced.manifest["stringHostRoles"];
        let src = format!(
            "import CertDecode\nopen CertPrelude\nset_option maxRecDepth 200000\n\n\
             def bytesN : Nat := 0x{}\n\
             def bytesLen : Nat := {}\n\n\
             example : CertDecode.StringHost.roleTable bytesN bytesLen = some {} := rfl\n",
            hex_le(&bytes),
            bytes.len(),
            string_host_roles_lit(roles),
        );
        let (ok, report) = run_lean(&prelude, &src);
        assert!(
            ok,
            "F5 producer/kernel string-role differential DIVERGED on `{name}`:\n{report}"
        );
        checked += 1;
    }
    assert_eq!(checked, S1_FIXTURES.len() + 1);
    eprintln!(
        "F5 string-role differential PASS: {checked} modules (all certkit fixtures, including stringeq.av, + json.av)"
    );
}

/// Spike controls ported to the audited kernel path: changing add's first
/// arithmetic byte to sub removes add and makes sub ambiguous; changing sub's
/// byte to add creates two add candidates. Both classifiers must decline.
fn function_opcode_offsets(bytes: &[u8], target: u32) -> (u32, Vec<(usize, u8)>) {
    let mut imported = 0u32;
    let mut defined = 0u32;
    let mut found = Vec::new();
    for payload in wasmparser::Parser::new(0).parse_all(bytes) {
        match payload.expect("compiler-produced wasm must parse") {
            wasmparser::Payload::ImportSection(reader) => {
                for group in reader {
                    for import in group.expect("import group must parse") {
                        let (_, import) = import.expect("import must parse");
                        if matches!(import.ty, wasmparser::TypeRef::Func(_)) {
                            imported += 1;
                        }
                    }
                }
            }
            wasmparser::Payload::CodeSectionEntry(body) => {
                if imported + defined == target {
                    let mut operators = body.get_operators_reader().unwrap();
                    while !operators.eof() {
                        let offset = operators.original_position();
                        let operator = operators.read().expect("operator must parse");
                        let opcode = match operator {
                            wasmparser::Operator::I32Ne => Some(0x47),
                            _ => None,
                        };
                        if let Some(opcode) = opcode {
                            found.push((offset, opcode));
                        }
                    }
                }
                defined += 1;
            }
            _ => {}
        }
    }
    (imported, found)
}

/// F5 negative control: a valid i32.ne→i32.eq mutation in the loop body makes
/// the kernel's exact template comparison decline. The honest helper's index
/// comes from the producer's declared `stringHostRoles`.
#[test]
fn f5_mutated_string_eq_loop_opcode_changes_kernel_classification() {
    if !lake_available() {
        eprintln!("skipping F5 mutation control: `lake` not available");
        return;
    }
    let repo = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
    let prelude = build_prelude();
    let out = temp_dir("cdec-f5-mutation");
    std::fs::create_dir_all(&out).unwrap();
    // The certificate fixture deliberately stays on the one-comparison shape
    // covered by the String.eq wall. Ordinary runtime compilation can scalarise
    // a match whose literal arms are all one-byte ASCII, so this mutation test
    // owns a multi-byte control arm that keeps the host helper reachable.
    let runtime_fixture = out.join("runtime_stringeq.av");
    std::fs::write(
        &runtime_fixture,
        r#"module RuntimeStringEq
    intent =
        "keep the ordinary wasm String.eq loop reachable for byte mutation"
    exposes [quoteOrSelf, bump]

fn quoteOrSelf(c: String) -> String
    match c
        "\"" -> "\\\""
        "verbatim" -> "verbatim"
        _ -> c

fn bump(n: Int) -> Int
    n + 1
"#,
    )
    .unwrap();
    let produced = compile_certified(&repo, &runtime_fixture, "runtime_stringeq", &out);
    let bytes = produced.bytes;
    assert_eq!(
        produced.manifest["stringHostRoles"],
        serde_json::json!([{"function_index": 3, "role": "stringEq"}]),
        "the producer must classify exactly one String.eq helper"
    );
    let eq_idx = 3u32;
    let (imported, offsets) = function_opcode_offsets(&bytes, eq_idx);
    let mutation_offset = offsets
        .get(1)
        .expect("String.eq template has a second i32.ne in its loop")
        .0;
    let mut mutated = bytes.clone();
    assert_eq!(mutated[mutation_offset], 0x47);
    mutated[mutation_offset] = 0x46;
    wasmparser::Validator::new()
        .validate_all(&mutated)
        .expect("i32.eq mutation remains valid wasm");

    let def_idx = eq_idx - imported;
    let src = format!(
        "import CertDecode\nopen CertPrelude\nset_option maxRecDepth 200000\n\n{TEST_HELPERS}\n\
         def original : Nat := 0x{}\n\
         def mutated : Nat := 0x{}\n\
         def bytesLen : Nat := {}\n\n\
         example : CertDecode.StringHost.roleTable original bytesLen = some [(3, .eq)] := rfl\n\
         example : CertDecode.StringHost.roleTable mutated bytesLen = some [] := rfl\n\
         example : (CertDecodeTest.scanDefined original bytesLen {def_idx}).bind (fun ops => ops[26]?) = some .i32Ne := rfl\n\
         example : (CertDecodeTest.scanDefined mutated bytesLen {def_idx}).bind (fun ops => ops[26]?) = some .other := rfl\n",
        hex_le(&bytes),
        hex_le(&mutated),
        bytes.len(),
    );
    let (ok, report) = run_lean(&prelude, &src);
    assert!(ok, "F5 kernel mutation control failed:\n{report}");
}

const TWO_EQ_WAT: &str = r#"
(module
  (type $string (array (mut i8)))
  (type $eqsig (func (param (ref null $string)) (param (ref null $string)) (result i32)))
  (func $eq0 (type $eqsig) (local i32 i32)
    local.get 0 array.len local.get 1 array.len i32.ne
    if i32.const 0 return end
    local.get 0 array.len local.set 2 i32.const 0 local.set 3
    block loop
      local.get 3 local.get 2 i32.ge_u br_if 1
      local.get 0 local.get 3 array.get_u $string
      local.get 1 local.get 3 array.get_u $string i32.ne
      if i32.const 0 return end
      local.get 3 i32.const 1 i32.add local.set 3 br 0
    end end
    i32.const 1)
  (func $eq1 (type $eqsig) (local i32 i32)
    local.get 0 array.len local.get 1 array.len i32.ne
    if i32.const 0 return end
    local.get 0 array.len local.set 2 i32.const 0 local.set 3
    block loop
      local.get 3 local.get 2 i32.ge_u br_if 1
      local.get 0 local.get 3 array.get_u $string
      local.get 1 local.get 3 array.get_u $string i32.ne
      if i32.const 0 return end
      local.get 3 i32.const 1 i32.add local.set 3 br 0
    end end
    i32.const 1)
  (export "eq0" (func $eq0)))
"#;

/// Positive no-uniqueness control: two exact String.eq helpers are both kept.
#[test]
fn f5_two_eq_helpers_are_both_classified_without_uniqueness_decline() {
    if !lake_available() {
        eprintln!("skipping F5 two-eq control: `lake` not available");
        return;
    }
    let bytes = wat::parse_str(TWO_EQ_WAT).expect("two-eq GC WAT must compile");
    wasmparser::Validator::new()
        .validate_all(&bytes)
        .expect("two-eq module must validate");
    let prelude = build_prelude();
    let src = format!(
        "import CertDecode\nopen CertPrelude\nset_option maxRecDepth 200000\n\n\
         def bytesN : Nat := 0x{}\n\
         def bytesLen : Nat := {}\n\n\
         example : CertDecode.StringHost.roleTable bytesN bytesLen = some [(0, .eq), (1, .eq)] := rfl\n",
        hex_le(&bytes),
        bytes.len(),
    );
    let (ok, report) = run_lean(&prelude, &src);
    assert!(ok, "F5 kernel two-eq control failed:\n{report}");
}

// ---- main differential + coverage ---------------------------------------

#[test]
fn cert_decode_three_way_differential() {
    if !lake_available() {
        eprintln!("skipping cert decode test: `lake` not available");
        return;
    }
    if !python_available() {
        eprintln!("skipping cert decode test: `python3` not available");
        return;
    }

    let repo = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
    let prelude = build_prelude();
    let out = temp_dir("cdec-wasm");
    std::fs::create_dir_all(&out).unwrap();

    // Repo fixtures plus the test-authored effectful module (real emitter
    // round-trip either way; the extra module is the import-section witness).
    let imports_av = out.join(format!("{IMPORTS_FIXTURE_NAME}.av"));
    std::fs::write(&imports_av, IMPORTS_FIXTURE_SRC).unwrap();
    let mut modules: Vec<(String, PathBuf)> = FIXTURES
        .iter()
        .map(|f| {
            (
                f.to_string(),
                repo.join(format!("tools/certkit/fixtures/{f}.av")),
            )
        })
        .collect();
    modules.push((IMPORTS_FIXTURE_NAME.to_string(), imports_av));

    for (fixture, av_path) in &modules {
        let produced = compile_certified(&repo, av_path, fixture, &out);
        let bytes = produced.bytes.clone();
        let wasm_path = out
            .join(format!("{fixture}-certified"))
            .join(format!("{fixture}.wasm"));
        let oracle = oracle_json(&repo, &wasm_path);

        // The import-section witness must actually witness something: a lowering
        // change that drops the imports would make this coverage vacuous again.
        if fixture.as_str() == IMPORTS_FIXTURE_NAME {
            assert!(
                !oracle["imports"].as_array().unwrap().is_empty(),
                "{fixture}: expected a non-empty import section (effect lowering changed?)"
            );
        }

        let mut src = String::new();
        src.push_str("import CertDecode\nopen CertPrelude\n\n");
        src.push_str(TEST_HELPERS);
        src.push('\n');
        src.push_str(&format!("def bytesN : Nat := 0x{}\n", hex_le(&bytes)));
        src.push_str(&format!("def bytesLen : Nat := {}\n\n", bytes.len()));

        // Section-level bindings (oracle: Python byte decoder). The test-only
        // walker uses production `readU` and traverses the ENTIRE file, so a
        // malformed frame anywhere still fails the differential.
        let sections: Vec<String> = oracle["sections"]
            .as_array()
            .unwrap()
            .iter()
            .map(|s| s.as_u64().unwrap().to_string())
            .collect();
        src.push_str(&format!(
            "example : CertDecodeTest.walkIds 64 (bytesN >>> 64) (bytesLen - 8) = some [{}] := rfl\n",
            sections.join(", ")
        ));
        src.push_str(&format!(
            "example : CertDecode.decodeExports bytesN bytesLen = some {} := rfl\n",
            exports_lit(&oracle["exports"])
        ));
        src.push_str(&format!(
            "example : CertDecode.decodeImports bytesN bytesLen = some {} := rfl\n",
            imports_lit(&oracle["imports"])
        ));
        // The Python oracle reports the carrier three-state directly: a struct
        // index, or `null` when the type section decodes and holds none. Pin
        // BOTH kernel readings of it — `decodeCarrier`, which collapses "absent"
        // onto "unreadable", and `carrierState`, which keeps them apart so a
        // carrierless module has a state to declare.
        match oracle["carrier"].as_u64() {
            Some(c) => {
                src.push_str(&format!(
                    "example : CertDecode.decodeCarrier bytesN bytesLen = some {c} := rfl\n\
                     example : CertDecode.carrierState bytesN bytesLen = some (some {c}) := rfl\n"
                ));
            }
            None => {
                src.push_str(
                    "example : CertDecode.decodeCarrier bytesN bytesLen = none := rfl\n\
                     example : CertDecode.carrierState bytesN bytesLen = some none := rfl\n",
                );
            }
        }

        // Producer oracle: every claimed entry of `Plans.lean` that the module
        // exports under its label is exported at the function index the
        // Python oracle's export map and the kernel's `decodeExports` both
        // give that name, and the producer's declared carrier is the one both
        // decoders read. (A claimed function need not be exported: the wall
        // binds it by index.)
        for (name, claimed, func_idx) in planned_entries(&produced.plans_lean) {
            let exported = oracle["exports"]
                .as_array()
                .unwrap()
                .iter()
                .find(|e| e[0].as_str() == Some(name.as_str()));
            let Some(exported) = exported.filter(|_| claimed) else {
                continue;
            };
            assert_eq!(
                exported[1].as_u64(),
                Some(u64::from(func_idx)),
                "{fixture}: claimed export {name}→{func_idx} not in the decoded export map"
            );
            src.push_str(&format!(
                "example : (CertDecode.decodeExports bytesN bytesLen).bind (fun m => m.lookup {}) = some {func_idx} := rfl\n",
                lean_str(&name)
            ));
        }
        let declared_carrier = produced.manifest["carrier_type_index"].as_u64();
        assert_eq!(
            declared_carrier,
            oracle["carrier"].as_u64(),
            "{fixture}: the producer's declared carrier differs from the oracle carrier"
        );

        let (ok, report) = run_lean(&prelude, &src);
        assert!(
            ok,
            "decoder differential DIVERGED on `{fixture}` (kernel rejected a binding):\n{report}"
        );
    }

    // Axiom footprint: the verdict path must stay on `[propext]` — no `sorryAx`,
    // no `native_decide` / `ofReduceBool` escape hatch (brief constraint). Pin
    // it as a regression on the richest fixture's export map (certprobe2).
    {
        let certprobe2 = out.join("certprobe2-certified").join("certprobe2.wasm");
        let bytes = std::fs::read(&certprobe2).unwrap();
        let oracle = oracle_json(&repo, &certprobe2);
        let mut src = String::new();
        src.push_str("import CertDecode\nopen CertPrelude\n\n");
        src.push_str(&format!("def bytesN : Nat := 0x{}\n", hex_le(&bytes)));
        src.push_str(&format!("def bytesLen : Nat := {}\n\n", bytes.len()));
        src.push_str(&format!(
            "theorem tExports : CertDecode.decodeExports bytesN bytesLen = some {} := rfl\n",
            exports_lit(&oracle["exports"])
        ));
        src.push_str("#print axioms tExports\n");
        let (ok, report) = run_lean(&prelude, &src);
        assert!(ok, "axiom-footprint witness failed to build:\n{report}");
        assert!(
            report.contains("propext"),
            "axiom line missing propext:\n{report}"
        );
        for forbidden in [
            "sorryAx",
            "ofReduceBool",
            "native",
            "Classical.choice",
            "Quot.sound",
        ] {
            assert!(
                !report.contains(forbidden),
                "verdict path carries a non-[propext] axiom `{forbidden}`:\n{report}"
            );
        }
    }
}

// ---- mutation suite ----------------------------------------------------

/// Minimal section walk: returns (id, body_start, size) for each section.
fn walk_sections(b: &[u8]) -> Vec<(u8, usize, usize)> {
    let mut i = 8usize;
    let mut secs = Vec::new();
    while i < b.len() {
        let id = b[i];
        i += 1;
        let (size, ni) = read_uleb(b, i);
        secs.push((id, ni, size));
        i = ni + size;
    }
    secs
}

fn read_uleb(b: &[u8], mut i: usize) -> (usize, usize) {
    let mut r = 0usize;
    let mut s = 0u32;
    loop {
        let x = b[i];
        i += 1;
        r |= ((x & 0x7f) as usize) << s;
        if x & 0x80 == 0 {
            break;
        }
        s += 7;
    }
    (r, i)
}

fn encode_uleb(mut value: usize) -> Vec<u8> {
    let mut out = Vec::new();
    loop {
        let mut byte = (value & 0x7f) as u8;
        value >>= 7;
        if value != 0 {
            byte |= 0x80;
        }
        out.push(byte);
        if value == 0 {
            return out;
        }
    }
}

/// Offset of the funcidx byte of the export named `name` (single-byte index).
fn export_funcidx_offset(b: &[u8], name: &str) -> usize {
    let secs = walk_sections(b);
    let (_, start, _) = *secs.iter().find(|s| s.0 == 7).unwrap();
    let (cnt, mut i) = read_uleb(b, start);
    for _ in 0..cnt {
        let (nlen, ni) = read_uleb(b, i);
        let this = std::str::from_utf8(&b[ni..ni + nlen]).unwrap_or("");
        i = ni + nlen;
        let _kind = b[i];
        i += 1;
        let idx_off = i;
        let (_idx, ni2) = read_uleb(b, i);
        i = ni2;
        if this == name {
            return idx_off;
        }
    }
    panic!("export {name} not found");
}

#[test]
fn cert_decode_mutations_fail_closed() {
    if !lake_available() {
        eprintln!("skipping cert decode mutation test: `lake` not available");
        return;
    }

    let repo = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
    let prelude = build_prelude();
    let out = temp_dir("cdec-mut-wasm");
    std::fs::create_dir_all(&out).unwrap();

    let bytes = compile_wasm_at(
        &repo,
        &repo.join("tools/certkit/fixtures/certprobe2.av"),
        "certprobe2",
        &out,
    );
    let oracle = oracle_json(&repo, &out.join("certprobe2.wasm"));
    let carrier = oracle["carrier"]
        .as_u64()
        .expect("certprobe2 carries the Int carrier");

    // helper: build a witness over an explicit byte array + a single example.
    let witness = |b: &[u8], example: &str| -> String {
        format!(
            "import CertDecode\nopen CertPrelude\n\n{}\ndef bytesN : Nat := 0x{}\ndef bytesLen : Nat := {}\n\n{example}\n",
            TEST_HELPERS,
            hex_le(b),
            b.len()
        )
    };

    // M2: flip a byte in a decoder-skipped section (memory, id 5) → the decoded
    // obligations are unchanged.
    {
        let secs = walk_sections(&bytes);
        let mem = secs.iter().find(|s| s.0 == 5).expect("memory section");
        let off = mem.1 + mem.2 - 1; // last content byte of the memory section
        let mut m = bytes.clone();
        m[off] ^= 0x01;
        assert_ne!(m, bytes);
        let example = format!(
            "example : CertDecode.decodeCarrier bytesN bytesLen = some {carrier} := rfl\n\
             example : (CertDecode.decodeExports bytesN bytesLen).isSome = true := rfl"
        );
        let (ok, report) = run_lean(&prelude, &witness(&m, &example));
        assert!(
            ok,
            "M2: a flip in a skipped section must leave the decode unchanged:\n{report}"
        );
    }

    // M3: relabel sumTo's export funcidx → the decoded export map changes.
    {
        let off = export_funcidx_offset(&bytes, "sumTo");
        assert_eq!(bytes[off], 1, "sumTo export funcidx shape changed");
        let example =
            "example : (CertDecode.decodeExports bytesN bytesLen).bind (fun m => m.lookup \"sumTo\") = some 1 := rfl"
                .to_string();
        // positive control: sumTo → 1 in the un-mutated export map …
        let (ok0, r0) = run_lean(&prelude, &witness(&bytes, &example));
        assert!(
            ok0,
            "M3 positive control: original export map must hold:\n{r0}"
        );
        let mut m = bytes.clone();
        m[off] = 5; // relabel to another defined function index
        // … and fails only because the funcidx was relabelled.
        let (ok, report) = run_lean(&prelude, &witness(&m, &example));
        assert!(
            !ok,
            "M3: an export relabel must change the decoded funcidx:\n{report}"
        );
    }

    // M4: overlong LEB in a section size → the walk decodes to none. Rewrite the
    // memory section's 1-byte size as an overlong two-byte encoding.
    {
        let secs = walk_sections(&bytes);
        let mem = secs.iter().find(|s| s.0 == 5).expect("memory section");
        // the size LEB sits just before the body start; find its extent.
        let (_size, after) = read_uleb(&bytes, mem.1 - 1); // 1-byte size assumed
        assert_eq!(after, mem.1, "memory section size is not a single byte");
        let size_byte = bytes[mem.1 - 1];
        assert!(size_byte < 0x80);
        let mut m: Vec<u8> = bytes[..mem.1 - 1].to_vec();
        m.push(size_byte | 0x80); // continuation set …
        m.push(0x00); // … then a trailing zero → overlong (rejected)
        m.extend_from_slice(&bytes[mem.1..]);
        let example = "example : CertDecode.decodeExports bytesN bytesLen = none := rfl\n\
             example : CertDecode.moduleFramingValid bytesN bytesLen = false := rfl"
            .to_string();
        let (ok, report) = run_lean(&prelude, &witness(&m, &example));
        assert!(
            ok,
            "M4: an overlong size LEB must make the section walk fail closed:\n{report}"
        );
    }

    // M5: truncation inside the code section → the code locations decode to none, while
    // the (earlier) export section still decodes.
    {
        let secs = walk_sections(&bytes);
        let (_, cstart, _) = *secs.iter().find(|s| s.0 == 10).unwrap();
        let (_nf, i) = read_uleb(&bytes, cstart);
        let (sz0, ni) = read_uleb(&bytes, i);
        let (_sz1, ni2) = read_uleb(&bytes, ni + sz0);
        let cut = ni2 + 3; // 3 bytes into sumTo's entry, mid-body
        let m = bytes[..cut].to_vec();
        let example = "example : CertDecode.codeLocs bytesN bytesLen = none := rfl\n\
             example : (CertDecode.decodeExports bytesN bytesLen).isSome = true := rfl\n\
             example : CertDecode.moduleFramingValid bytesN bytesLen = false := rfl"
            .to_string();
        let (ok, report) = run_lean(&prelude, &witness(&m, &example));
        assert!(
            ok,
            "M5: a truncated code section must decode to none, exports intact:\n{report}"
        );
    }

    // M7 (bounded-section GuardIso): keep every byte but declare the code
    // section one byte shorter. The old suffix cursor could borrow that byte
    // from the following module suffix; the bounded payload/body view must
    // decline the code and the whole-file framing walk.
    {
        let secs = walk_sections(&bytes);
        let (_, cstart, csize) = *secs.iter().find(|s| s.0 == 10).unwrap();
        let size_start = secs
            .iter()
            .find(|s| s.0 == 10)
            .map(|_| {
                let mut i = cstart - 1;
                while bytes[i] & 0x80 != 0 {
                    i -= 1;
                }
                // Walk backwards across continuation bytes to the section-id
                // successor. For this fixture the code size uses two bytes.
                while i > 8 && bytes[i - 1] & 0x80 != 0 {
                    i -= 1;
                }
                i
            })
            .unwrap();
        let (_old, size_end) = read_uleb(&bytes, size_start);
        assert_eq!(size_end, cstart);
        let encoded = encode_uleb(csize - 1);
        assert_eq!(encoded.len(), cstart - size_start);
        let mut m = bytes.clone();
        m[size_start..cstart].copy_from_slice(&encoded);
        let example = "example : CertDecode.codeLocs bytesN bytesLen = none := rfl\n\
             example : CertDecodeTest.walkIds 64 (bytesN >>> 64) (bytesLen - 8) = none := rfl\n\
             example : CertDecode.moduleFramingValid bytesN bytesLen = false := rfl"
            .to_string();
        let (ok, report) = run_lean(&prelude, &witness(&m, &example));
        assert!(
            ok,
            "M7: a declared-size/content mismatch must decline at the bounded section wall:\n{report}"
        );
    }
}
