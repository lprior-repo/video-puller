import gleam/erlang/process
import gleam/string
import gleeunit/should
import tooling/system

pub fn cleanup_runs_without_hiding_the_original_failure_test() {
  let cleaned = process.new_subject()
  system.attempt(fn() {
    system.protect(fn() { panic as "original failure" }, fn() {
      process.send(cleaned, Nil)
      panic as "cleanup failure"
    })
  })
  |> should.be_error
  |> string.contains("original failure")
  |> should.be_true
  process.receive(cleaned, 100) |> should.equal(Ok(Nil))
}

pub fn cleanup_failure_after_success_still_fails_test() {
  system.attempt(fn() {
    system.protect(fn() { Nil }, fn() { panic as "cleanup failure" })
  })
  |> should.be_error
  |> string.contains("cleanup failure")
  |> should.be_true
}
