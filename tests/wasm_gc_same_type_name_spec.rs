//! Two modules may each declare a type of the same name, one a record and
//! the other a sum. wasm-gc looked a dependency's type up by its qualified
//! name and, not finding it among the records, settled for the entry's
//! record of the same bare name, so the module it wrote did not validate.
#![cfg(feature = "wasm")]

#[path = "support/aver_cmd.rs"]
mod aver_cmd;

use aver_cmd::aver_bin;

use std::fs;
use std::process::Command;

const SUM: &str = "type Memory\n    Bit(Bool)\n    One(Memory)\n\nfn blank(deep: Int) -> Memory\n    ? \"So deep.\"\n    match deep <= 0\n        true -> Memory.Bit(false)\n        false -> Memory.One(blank(deep - 1))\n\nfn size(memory: Memory) -> Int\n    ? \"How deep it is.\"\n    match memory\n        Memory.Bit(_) -> 0\n        Memory.One(inner) -> 1 + size(inner)\n";

const RECORD: &str = "record Memory\n    count: Int\n    names: List<String>\n\nfn blank(count: Int) -> Memory\n    ? \"No names.\"\n    Memory(count = count, names = [\"a\"])\n\nfn size(memory: Memory) -> Int\n    ? \"The count and the names.\"\n    memory.count + List.len(memory.names)\n";

fn printed(tag: &str, dependency: &str, entry: &str) -> String {
    let dir = std::env::temp_dir().join(format!("aver-same-name-{tag}-{}", std::process::id()));
    fs::remove_dir_all(&dir).ok();
    fs::create_dir_all(&dir).expect("create temp dir");
    fs::write(
        dir.join("inner.av"),
        format!("module Inner\n    intent = \"One Memory.\"\n    exposes [Memory, blank, size]\n    effects []\n\n{dependency}"),
    )
    .expect("write inner.av");
    let main = dir.join("outer.av");
    fs::write(
        &main,
        format!("module Outer\n    intent = \"Another Memory.\"\n    depends [Inner]\n    effects [Console.print]\n\n{entry}\nfn main() -> Unit\n    ? \"Both sizes.\"\n    ! [Console.print]\n    Console.print(\"{{size(blank(3))}} {{Inner.size(Inner.blank(5))}}\")\n"),
    )
    .expect("write outer.av");
    let output = Command::new(aver_bin())
        .args(["run", "--wasm-gc", "--module-root"])
        .arg(&dir)
        .arg(&main)
        .output()
        .expect("run aver");
    fs::remove_dir_all(&dir).ok();
    assert!(
        output.status.success(),
        "{tag}: {}{}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
    String::from_utf8_lossy(&output.stdout).trim().to_string()
}

#[test]
fn a_record_in_the_entry_is_not_a_sum_of_the_same_name_in_a_dependency() {
    assert_eq!(printed("record-over-sum", SUM, RECORD), "4 5");
}

#[test]
fn a_sum_in_the_entry_is_not_a_record_of_the_same_name_in_a_dependency() {
    assert_eq!(printed("sum-over-record", RECORD, SUM), "3 6");
}

#[test]
fn two_sums_and_two_records_stay_apart() {
    assert_eq!(printed("two-sums", SUM, SUM), "3 5");
    assert_eq!(printed("two-records", RECORD, RECORD), "4 6");
}
