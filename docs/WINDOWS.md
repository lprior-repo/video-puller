# Video Puller with Jellyfin on Windows

## Start here

1. Download **VideoPuller-Setup.exe** from the newest
   [Windows preview release](https://github.com/lprior-repo/video-puller/releases).
2. Run Setup, choose where to save videos, and click **Install**.
3. Let Setup open the bundled Jellyfin installer if you need Jellyfin.
4. Open **Video Puller**, add your channels in the dashboard, and add the displayed
   library folder to Jellyfin.

The package targets **Windows 11 x64**. It includes the download tools and runtime,
so no Docker, WSL, Python, Gleam or Erlang installation is needed. A normal Windows
installer and Start menu entry replace the command-line setup.

## 1. Run Setup

Download the EXE directly from the release's Assets section. A matching SHA-256
file is available there if you want to verify the download. The release is
published only after its Windows build and acceptance tests pass.

Choose a video folder with enough free space. The default is **VideoPuller**
inside your Windows Videos folder; a dedicated folder on another local disk is
also suitable. Setup shows your chosen location. Keep the application database
and settings on a local fixed disk.

Setup offers **Install Jellyfin** when it does not detect an existing registered
Jellyfin installation. A short dialog explains the next step, then opens the
bundled official Jellyfin installer. Choose its **Basic/standard** installation
for an ordinary Windows desktop. Jellyfin's installer may request administrator
permission. It retains its own setup wizard; Video Puller does not invent an
administrator password or silently choose a Windows service account.

An existing registered Jellyfin installation is preserved. Cancelling the
Jellyfin installer leaves a clear status and lets you continue with Video Puller;
Jellyfin can be installed later. Do not interpret that as a completed Jellyfin
account or library setup.

The downloader itself installs for your Windows user. If its Microsoft Visual C++
runtime prerequisite is missing, Setup can run the bundled Microsoft installer;
that prerequisite may also request administrator permission.

Starting Video Puller when you sign in to Windows is optional. The installer can
open the app when it finishes. Later, use **Video Puller** in the Start menu.

## 2. Use the small control window

The small Video Puller window provides the everyday actions:

- Open the local Video Puller dashboard.
- Open Jellyfin.
- Save and open an editable subscriptions text file.
- Start or stop the downloader and open its video folder.

The tray menu keeps these controls available while the app runs in the background.
You do not need to leave a PowerShell window open. A repeated launch opens the
existing app rather than starting a second downloader. Quitting Video Puller
stops its downloader; Jellyfin has its own lifecycle.

The dashboard is normally at <http://127.0.0.1:8080>. It is an administrative
interface for this PC. Jellyfin is the playback interface for your TV, phone
and other computers.

## 3. Add subscriptions in the dashboard

The first-run page puts **Add channel** in view. Paste a public YouTube channel,
playlist or video URL and optionally give it a display name. The option to start
automatic downloads is visible on the form; you can leave it off to save channels
first. The result tells you whether the channel was added or was already saved.

The page displays the actual saved subscription list, including changes waiting
for the worker to apply them. Existing text-file subscriptions continue to use
the same channel list and reconciliation engine.

### Use your existing text file

Expand **Use a subscriptions file**. You can:

- **Download my current list** to get your actual saved subscriptions.
- **Create subscriptions.txt** to get a small commented example file.
- **Import subscriptions.txt** after choosing your edited file.

The small desktop window's **Subscriptions file…** action also saves an editable
copy of your current list and opens it in Notepad. Save your changes, then import
that file in the dashboard.

Use one entry per line:

    # My subscriptions
    Channel name = https://www.youtube.com/@YourChannel
    https://www.youtube.com/@AnotherChannel

A plain URL works; the name before the equals sign is optional. Blank lines and
lines beginning with # are ignored. Save as UTF-8 with a .txt extension.

Simple file import **adds** to your existing subscriptions and skips duplicates.
Removing a line from an imported copy does not remove that channel from the
application. Invalid or empty files show an error before any channels are added.
The file limit is 256 KiB.

Replacing the entire desired channel list remains a separate advanced action.
Use it deliberately: removed channels stop downloading and their managed
library folders are retired. Do not edit private reconciliation files while the
app is running.

### Understand the controls

**Pause automatic checks** pauses future scheduled checks. A check already in
progress is allowed to finish, and the page says so. Resume automatic checks
before requesting another manual check. The UI reports saved settings, active
work and errors separately instead of treating a button click as a completed
download.

New installations start with no channels, one worker, backfill disabled, five
recent videos per channel and a 5 GiB free-space reserve. They do not read a
browser profile or use YouTube cookies. Watched-video deletion is off.

Keep retention days at **0** for the first download. A nonzero value also prunes
older managed videos; it is not just a search filter. Advanced settings explain
this before you change it.

## 4. Finish Jellyfin setup

Open Jellyfin from the control window or visit <http://127.0.0.1:8096>.
Its first-run wizard creates your Jellyfin administrator account.

Add a library with:

| Setting | Value |
| --- | --- |
| Content type | Shows |
| Name | YouTube |
| Folder | The exact library folder shown in the Video Puller dashboard |

Use the dashboard's copy action for the folder. For example, choosing
D:\Media\YouTube during Setup produces D:\Media\YouTube\library.

Prefer local NFO metadata and artwork for this library. Disable unrelated online
TV metadata providers so a YouTube channel is not matched to a broadcast show.
Subscription downloads are arranged as a channel/show, year/season and
video/episode. One-off downloads use a separate downloads folder.

No Jellyfin API key is needed for ordinary file-based playback. Once the first
download finishes, scan the library in Jellyfin, open the channel and play the
episode. Check its title, picture, audio and seeking before importing a large
channel list.

For details of Jellyfin's own installer and wizard, see its
[official Windows guide](https://jellyfin.org/docs/general/installation/windows/).
Its container guide recommends a native installation for a Windows host.

## 5. Watch from another device at home

In the Jellyfin app on another device, connect to the Windows PC's LAN address,
for example:

    http://192.168.1.50:8096

Use your PC's real address; localhost on a phone refers to the phone itself.
Allow Jellyfin's TCP port 8096 through Windows Firewall on your private network.
Home-network playback does not require router port forwarding. See
[Jellyfin networking](https://jellyfin.org/docs/general/networking/) for discovery,
HTTPS and more advanced setups.

Keep the Windows PC awake while serving media. Reserving its address in your
router avoids changing the server address after DHCP changes. The downloader
dashboard remains local even when Jellyfin is available on the LAN.

## Where your files live

| Purpose | Default location |
| --- | --- |
| Desktop app | %LOCALAPPDATA%\VideoPuller\VideoPuller.exe |
| Versioned application | %LOCALAPPDATA%\VideoPuller\releases\win-&lt;commit&gt; |
| Private database, settings and download history | %LOCALAPPDATA%\VideoPuller\state |
| Daily private state snapshots | %LOCALAPPDATA%\VideoPuller\backups |
| Jellyfin subscription library | Your selected video folder, then library |
| One-off downloads | Your selected video folder, then downloads |
| Incomplete work | Your selected video folder, then .working |

The private state folder is restricted to your Windows user, SYSTEM and local
administrators. Jellyfin needs access only to the media library. Application
versions, private state and downloaded media are kept separately.

For a Google Takeout import, the existing subscriptions.csv workflow remains:
place the export under the private state folder's ytdl-sub directory. Startup
or the next poll imports it and renames it to subscriptions.csv.imported.
This does not sign in to Google.

## Starting with Windows

Choose the sign-in startup option in Setup to start the downloader after your
Windows user signs in. It starts in the background without opening a browser
each time. This is per-user startup; it does not run before sign-in.

Jellyfin has its own startup setting. For unattended Jellyfin operation before
sign-in, follow its separate
[Windows Service guide](https://jellyfin.org/docs/general/installation/advanced/windows/).
That advanced configuration is not silently applied by Video Puller.

## Advanced settings and optional Jellyfin API integration

Stop Video Puller before editing
`%LOCALAPPDATA%\VideoPuller\state\windows-config.json`. The JSON contains the
installed paths, port, free space reserve and `subscription_backfill` setting.
Changing the port changes the local UI address on the next start. Set
`subscription_backfill` to the JSON boolean `true` only when you want the full
historical download pass. Larger archives need correspondingly more disk space.

The `jellyfin` object is optional integration configuration:

```json
"jellyfin": {
  "url": "http://127.0.0.1:8096",
  "api_key_file": "",
  "library_id": "",
  "user_id": "",
  "delete_watched": false
}
```

Empty key/library/user fields select file-only operation. For API integration,
create a Jellyfin API key for this app, place the token in a private text file
under the state directory, and supply its absolute path plus the **YouTube
library ID** and the intended **Jellyfin user ID**. All three are required;
incomplete configuration is an error. In JSON, double Windows backslashes or
use forward slashes. Do not put an API token into a shared media directory or
commit it to Git.

`delete_watched: false` is the default even with API integration configured.
Setting it to the boolean `true` explicitly permits watched-video cleanup for
that configured user. Keep it false if another person should be able to watch
the same archive later. YouTube browser-session import is not exposed by this
Windows launcher; anonymous public-channel requests are the default.

Moving storage is a separate operation: installing an upgrade preserves existing
storage paths. Do not point an existing database at an unrelated archive by
editing a path casually. Back up the state and preserve the library's ytdl-sub
download archives before a planned migration.

## Hardware acceleration in Jellyfin

First test normal playback. If a client needs transcoding, choose the method
matching the Windows host's actual GPU: **Intel QSV**, **NVIDIA NVENC**, or
**AMD AMF**. Follow the corresponding vendor section of
[Jellyfin's hardware acceleration guide](https://jellyfin.org/docs/general/post-install/transcoding/hardware-acceleration/).
Test a video at a lower playback bitrate to force transcoding and confirm the
expected GPU engine is used. Direct-play-compatible media does not need a
transcoding GPU just to be served.

Jellyfin's installer includes its own customized FFmpeg. Keep it separate from
the downloader's bundled FFmpeg; do not replace Jellyfin's copy with this one.

## Updates, backups and removal

Updates are manual: download the newer **VideoPuller-Setup.exe** and run Setup
again. Setup closes this installation's desktop app and downloader before
replacing program files. Existing settings, channel lists and storage paths are
preserved. A registered Jellyfin installation is not automatically upgraded by
this operation; update Jellyfin through its own installer when you choose.

The application payload is staged and checked before the active release changes.
Dependency downloads are pinned by version and SHA-256 during the build, with no
silent latest/nightly fallback or runtime updater.

Before updating, make a stopped-state copy of the entire private state directory.
Back up the media separately if you need the actual videos protected. Preserve
the `.ytdl-sub-…-download-archive.json` files alongside the media: they prevent
unwanted repeat downloads. The installer preserves old release directories, but
switching back to old code after a schema migration is not a database rollback;
use the matching stopped-state backup.

The launcher also enables the application's daily consistent SQLite/state
snapshots under the private `backups` directory, outside live state. These
snapshots are on the same machine, so keep an independent backup if loss of that
disk would matter. They do not contain the downloaded video library.

To remove the app, open **Windows Settings → Apps → Installed apps**, find
**Video Puller**, and choose **Uninstall**.

This stops only this installation's recorded server job, removes its release
files and startup shortcut, and **preserves the database, channel list, settings,
installation record and downloaded media**. Jellyfin remains installed and can
be removed separately through Windows Settings. Reinstall Video Puller to reuse
its preserved state. There is no purge-media option.

## Build from source on Windows

Use a clean committed checkout. Install the exact Erlang and Gleam versions in
`mise.toml`, rebar3, Git, and Visual Studio Build Tools with the Desktop development
with C++ workload. Open an **x64 Native Tools Command Prompt**, then PowerShell
from that prompt so `cl.exe` uses the x64 toolchain. Run from the repository root:

```powershell
powershell -NoProfile -ExecutionPolicy Bypass -File .\deploy\windows\build.ps1
powershell -NoProfile -ExecutionPolicy Bypass -File .\deploy\windows\build-setup.ps1 -PackageDirectory .\dist\windows\video-puller-windows-x64 -OutputDirectory .\dist\windows
```

The result is under `dist\windows`. The build:

1. Checks the toolchain against the pinned versions and downloads Hex dependencies.
2. Compiles esqlite's unchanged embedded SQLite sources into a native Windows DLL
   using MSVC. Its Unix-only dependency build hook is replaced only in the local
   dependency cache for this build and restored in a `finally` block.
3. Exports the actual Gleam `entrypoint.ps1` shipment, and compiles the Windows
   desktop app, process and filesystem helpers with the inbox .NET Framework compiler.
4. Downloads the exact Windows OTP, ytdl-sub, yt-dlp, Deno and FFmpeg artifacts in
   `deploy/windows/dependencies.lock.json`, and verifies every SHA-256.
5. Produces the installer payload and a per-file integrity manifest, then builds
   the Setup executable with the pinned Inno Setup compiler and bundled official
   Jellyfin installer. The Setup executable receives a separate SHA-256 file.

Update dependency pins deliberately and rerun the Windows acceptance workflow.
The binaries keep their upstream licenses; this personal packaging path does
not relicense bundled components for redistribution.

## What the Windows workflow verifies

All test scenarios, fixtures, assertions, and release-publishing logic are written
in Gleam. Small native adapters expose Windows controls, process handles and
browser operations; they contain no test scenarios. The workflow uses the same
Gleam toolchain as the application and does not install a Python test runtime.
There is one downloadable installation path: `VideoPuller-Setup.exe`.

The CI job runs on `windows-2022` with an x64 toolchain. It builds the Windows
SQLite NIF, helpers and shipped runtime, installs the resulting payload into
paths containing spaces and Unicode, runs bundled tools, generates a local test
video with FFmpeg, starts the real application, checks loopback binding and
database health, changes settings over HTTP, stops/restarts, checks persisted
SQLite state, rejects concurrent startup/update, and verifies that uninstall
preserves state and media. It also exercises native free-space/volume queries,
Unicode-path ledger flushing, refusal to overwrite a published snapshot, and
the application's actual SQLite snapshot publication. Native process tests
exercise process-tree shutdown. Additional gates exercise the Setup executable,
desktop startup and shutdown, and opening/cancelling the bundled Jellyfin installer.

The browser gate runs the real shipped application in Microsoft Edge. It clicks
forms and checks persisted state and worker results, including:

| Screen | Interactions checked |
| --- | --- |
| Your library | Add a channel, copy the exact library path, create/export TXT, additive import, duplicates, malformed/oversized/non-UTF-8 files, and focus after an error |
| Subscription controls | Preserve a custom saved interval, start/pause real scheduling, show an active check accurately, reconcile saved media, and report a failed check without losing media |
| Download a video | Keyboard entry, preserved invalid input, all-or-nothing batch validation, successful batches, and the explicit YouTube start choice |
| Advanced settings | Save and reload every setting, preserve invalid drafts, reject invalid sizes, and verify the actual arguments used by the next download worker |
| Queue and History | Keep pending/active jobs visible, refresh completed work, filter completed/failed records, retry a failed job, and open containing folders |
| Desktop controls | Start/Stop, duplicate launches, quit/crash cleanup, actual TXT Save As and Notepad content, rejected private-file overwrite, and recovery |

The workflow saves screenshots of desktop dialogs and browser pages, including
populated, empty, error and narrow-screen states. Only successful Windows branch
pushes publish an immutable preview release; pull-request jobs do not publish releases.

Browser tests use controlled downloader commands and local fixture files; the
real scheduler, worker pool, database and web UI remain in use. They do not test
media playback or contact YouTube. No test accesses a browser profile.
A successful workflow proves that tested Windows Server runner
path; still perform the one-channel and Jellyfin playback walkthrough on your
Windows 11 PC. It does not certify account-specific YouTube access, every GPU or
Jellyfin client, network/removable storage, or hard power-loss behavior. Windows
file flushing/write-through support is used where available; no claim is made
that it provides POSIX directory-fsync guarantees on every filesystem.

## Troubleshooting

| Symptom | Check |
| --- | --- |
| Installer reports hash mismatch | Re-download the Setup executable from the chosen release; do not bypass verification. |
| Windows shows an unknown publisher | These personal preview builds are not code-signed. The download is tied to its source commit and checksum; a trusted signing certificate is needed to remove the unsigned-publisher friction. |
| UI does not open | Open Video Puller from the Start menu and read the status in its small window. Use View logs for details; another app may already use the configured port. |
| UI works only on this PC | Expected: administrative access is bound to loopback. Use Jellyfin for playback from other devices. |
| Startup says another instance is running | Open the existing tray app and stop it before retrying. Do not delete its lock file to bypass ownership checks. |
| Downloads pause because storage is low | Free space or change `min_free_gb` deliberately. The default reserves 5 GiB on the media volume. |
| Videos downloaded but Jellyfin is empty | Scan the correct `library` subdirectory, verify Shows content type and Jellyfin's filesystem permissions. |
| YouTube requests fail while `/health` works | Health includes database/scheduler and download/session fields separately. Read the poll error; process health alone does not imply a successful download. |
| No downloads after a restart | Confirm subscriptions are enabled and the selected channel file has a real URL. Retries preserve their backoff. |
| Removing lines from an imported file did not remove channels | File import adds channels. Complete-list replacement is a separate advanced action. |
| Jellyfin did not finish installing | Finish its own installer and first-run wizard. Video Puller reports cancellation separately from a completed Jellyfin setup. |
| Server disappears after sign-out or sleep | This downloader is a per-user sign-in app. Keep that session and PC running; Jellyfin's service mode is configured separately. |
