import gleeunit/should
import infra/platform

pub fn windows_drive_paths_remain_absolute_test() {
  platform.absolute_path("D:\\Media\\YouTube")
  |> should.equal("D:/Media/YouTube")
  platform.is_absolute("C:/Media") |> should.be_true()
  platform.is_absolute("C:relative") |> should.be_false()
}

pub fn unc_paths_preserve_server_and_share_test() {
  platform.absolute_path("\\\\server\\share\\videos")
  |> should.equal("//server/share/videos")
  platform.dirname("\\\\server\\share\\video.mp4")
  |> should.equal("//server/share")
}

pub fn drive_root_and_unicode_parent_test() {
  platform.absolute_path("D:\\Media\\library\\")
  |> should.equal("D:/Media/library")
  platform.absolute_path("D:\\") |> should.equal("D:/")
  platform.dirname("D:\\video.mp4") |> should.equal("D:/")
  platform.dirname("D:\\Media Files\\日本語\\video.mp4")
  |> should.equal("D:/Media Files/日本語")
  platform.basename("D:\\Media\\video.mp4") |> should.equal("video.mp4")
  platform.dirname("/video.mp4") |> should.equal("/")
  platform.dirname("video.mp4") |> should.equal(".")
}

pub fn joining_absolute_child_does_not_prefix_it_test() {
  platform.join("C:/state", "D:\\Media") |> should.equal("D:/Media")
  platform.join("D:/", "video.mp4") |> should.equal("D:/video.mp4")
  platform.join("/media", "video.mp4") |> should.equal("/media/video.mp4")
}
