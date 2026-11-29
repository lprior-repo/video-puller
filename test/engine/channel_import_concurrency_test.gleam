import engine/channel_import
import engine/ytdl_sub
import gleam/erlang/node
import gleam/erlang/process
import gleam/list
import gleam/option.{None}
import gleam/string
import gleeunit/should
import infra/platform
import simplifile
import tooling/system

pub fn concurrent_adds_share_the_reconciler_lock_and_keep_both_channels_test() {
  let assert Ok(root) = system.temp_directory("channel-import-concurrency-")
  system.protect(
    fn() {
      let path = root <> "/channels.txt"
      let assert Ok(_) =
        simplifile.write(path, "Keep = https://www.youtube.com/@keep\n")
      let key = path |> platform.absolute_path |> platform.path_key
      let lock = #(#(ChannelImportFfi, key), process.self())
      let assert True = set_lock(lock, [node.self()], 0)
      let events = process.new_subject()
      let workers =
        ["https://www.youtube.com/@first", "https://www.youtube.com/@second"]
        |> list.map(fn(url) {
          process.spawn_unlinked(fn() {
            process.send(events, Ready)
            process.send(
              events,
              Finished(channel_import.add_desired_channels(
                [ytdl_sub.Channel(None, url)],
                path,
              )),
            )
          })
        })
      system.protect(
        fn() {
          process.receive(events, 1000) |> should.equal(Ok(Ready))
          process.receive(events, 1000) |> should.equal(Ok(Ready))
          // Neither update may bypass the reconciler's existing lock owner.
          process.receive(events, 100) |> should.equal(Error(Nil))
          let assert True = del_lock(lock, [node.self()])
          let assert Ok(Finished(Ok(_))) = process.receive(events, 4000)
          let assert Ok(Finished(Ok(_))) = process.receive(events, 4000)
          let assert Ok(channels) = channel_import.read_desired_channels(path)
          channels
          |> list.map(fn(channel) { channel.url })
          |> list.sort(string.compare)
          |> should.equal([
            "https://www.youtube.com/@first",
            "https://www.youtube.com/@keep",
            "https://www.youtube.com/@second",
          ])
        },
        fn() {
          let _ = del_lock(lock, [node.self()])
          list.each(workers, process.kill)
        },
      )
    },
    fn() {
      let _ = system.remove_tree(root)
      Nil
    },
  )
}

type Event {
  Ready
  Finished(Result(channel_import.ImportSummary, String))
}

type LockModule {
  ChannelImportFfi
}

type Lock =
  #(#(LockModule, String), process.Pid)

@external(erlang, "global", "set_lock")
fn set_lock(lock: Lock, nodes: List(node.Node), retries: Int) -> Bool

@external(erlang, "global", "del_lock")
fn del_lock(lock: Lock, nodes: List(node.Node)) -> Bool
