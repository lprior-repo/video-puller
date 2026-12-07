/// Run the selected native acceptance suite with named EUnit cases.
@external(erlang, "acceptance_runner_ffi", "run")
pub fn run(cases: List(#(String, fn() -> Nil))) -> Nil
