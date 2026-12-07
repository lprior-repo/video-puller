import core/media_recovery
import gleeunit/should
import simplifile
import tooling/system

pub fn keeps_recoverable_media_until_deadline_and_plex_removal_test() {
  let root = "/tmp/test_media_recovery_" <> system.unique()
  let library = root <> "/library"
  let show = library <> "/Channel/Season 2026"
  let media = show <> "/video.mp4"
  let info = show <> "/video.info.json"
  let retired = root <> "/retired-library/Channel"
  let old_archive = root <> "/retired-library/Unmarked"
  let recovery = root <> "/reconciliation-recovery"

  simplifile.create_directory_all(show) |> should.be_ok
  simplifile.create_directory_all(retired) |> should.be_ok
  simplifile.create_directory_all(old_archive) |> should.be_ok
  simplifile.write(media, "video bytes") |> should.be_ok
  simplifile.write(info, "metadata") |> should.be_ok
  media_recovery.mark(retired, 1000) |> should.be_ok
  media_recovery.archive_episode(root, "AbC00123456", [media, info], 1000)
  |> should.be_ok
  simplifile.is_file(media) |> should.equal(Ok(False))
  simplifile.is_file(info) |> should.equal(Ok(False))
  let assert Ok([bundle]) = simplifile.read_directory(recovery)
  simplifile.read(recovery <> "/" <> bundle <> "/video.mp4")
  |> should.equal(Ok("video bytes"))
  simplifile.read(recovery <> "/" <> bundle <> "/video.info.json")
  |> should.equal(Ok("metadata"))

  media_recovery.purge_verified(root, library, 999, []) |> should.be_ok
  simplifile.is_directory(retired) |> should.equal(Ok(True))
  simplifile.is_directory(recovery <> "/" <> bundle) |> should.equal(Ok(True))
  media_recovery.purge_verified(root, library, 1000, [media]) |> should.be_ok
  simplifile.is_directory(retired) |> should.equal(Ok(True))
  simplifile.is_directory(recovery <> "/" <> bundle) |> should.equal(Ok(True))
  media_recovery.purge_verified(root, library, 1000, []) |> should.be_ok
  simplifile.is_directory(retired) |> should.equal(Ok(False))
  simplifile.is_directory(recovery <> "/" <> bundle) |> should.equal(Ok(False))
  simplifile.is_directory(old_archive) |> should.equal(Ok(True))
  system.remove_tree(root) |> should.be_ok
}
