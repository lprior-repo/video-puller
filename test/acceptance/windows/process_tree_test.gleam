import acceptance/windows/process_tree.{Entry}
import gleam/list
import gleam/option.{None, Some}
import gleeunit/should

pub fn valid_multiple_generations_remain_owned_test() {
  let entries = [
    entry(30, 20, 300),
    entry(10, 1, 100),
    entry(20, 10, 200),
    entry(40, 20, 200),
    entry(90, 1, 50),
  ]
  let assert Ok(found) = process_tree.descendants(entries, [10])
  list.map(found, fn(item) { item.pid }) |> should.equal([10, 20, 30, 40])
}

pub fn recycled_root_pid_does_not_claim_an_older_child_test() {
  let entries = [entry(10, 1, 500), entry(20, 10, 200), entry(30, 20, 600)]
  process_tree.descendants(entries, [10])
  |> should.equal(Ok([entry(10, 1, 500)]))
}

pub fn recycled_intermediate_pid_does_not_claim_older_descendants_test() {
  let root = entry(10, 1, 100)
  let current_child = entry(20, 10, 500)
  process_tree.descendants(
    [root, current_child, entry(30, 20, 200), entry(40, 30, 600)],
    [10],
  )
  |> should.equal(Ok([root, current_child]))
}

pub fn missing_parent_cannot_anchor_a_tree_test() {
  process_tree.descendants([entry(20, 10, 200)], [10])
  |> should.equal(Ok([]))
}

pub fn missing_creation_time_on_a_reachable_process_is_an_error_test() {
  process_tree.descendants(
    [entry(10, 1, 100), Entry(20, 10, "child.exe", None, "access denied")],
    [10],
  )
  |> should.be_error()
  Nil
}

pub fn missing_root_creation_time_cannot_anchor_a_tree_test() {
  process_tree.descendants(
    [Entry(10, 1, "root.exe", None, "access denied"), entry(20, 10, 200)],
    [10],
  )
  |> should.be_error()
  Nil
}

pub fn unknown_unrelated_process_does_not_affect_owned_tree_test() {
  let root = entry(10, 1, 100)
  process_tree.descendants(
    [root, Entry(90, 1, "unrelated.exe", None, "access denied")],
    [10],
  )
  |> should.equal(Ok([root]))
}

fn entry(pid: Int, parent: Int, created: Int) -> process_tree.Entry {
  Entry(pid, parent, "process.exe", Some(created), "")
}
