/// HTML Templates using Lustre SSR
///
/// Server-side rendered HTML templates for the video puller UI.
/// Uses Lustre's element API for type-safe HTML generation.
import domain/core_types.{
  type VideoStatus, Completed, Downloading, Failed, Pending, job_id_to_string,
}
import domain/media_server
import domain/subscription_types.{
  type SeenVideo, type SubscriptionConfig, type SubscriptionStatus,
}
import domain/types.{type VideoJob}
import engine/subscription_progress.{type Snapshot, Snapshot}
import engine/subscription_settings.{type Settings}
import engine/subscription_window
import engine/ytdlp
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/string
import infra/jellyfin
import lustre/attribute.{attribute, class, href, name, placeholder, type_}
import lustre/element.{type Element, text}
import lustre/element/html.{
  a, body, button, details, div, form, h1, h2, h4, head, html, img, input, label,
  li, link, main, meta, nav, option, p, script, select, span, style, summary,
  textarea, title, ul,
}

/// Base HTML layout wrapper
pub fn layout(page_title: String, content: Element(a)) -> String {
  html([attribute("lang", "en")], [
    head([], [
      meta([attribute("charset", "UTF-8")]),
      meta([
        name("viewport"),
        attribute("content", "width=device-width, initial-scale=1.0"),
      ]),
      title([], app_name() <> " - " <> page_title),
      link([
        attribute("rel", "stylesheet"),
        href("/static/styles.css"),
      ]),
      style([], inline_styles()),
    ]),
    body(
      [
        class(
          "min-h-screen bg-gray-900 text-gray-100 flex-layout"
          <> case media_server.from_env() {
            Ok(media_server.Jellyfin) -> " app-jellyfin"
            _ -> ""
          },
        ),
      ],
      [
        sidebar(page_title),
        main([class("main-content flex-grow px-4 py-8")], [content]),
      ],
    ),
  ])
  |> element.to_document_string
}

/// Inline CSS styles for the application
fn inline_styles() -> String {
  "
  * { box-sizing: border-box; margin: 0; padding: 0; }
  body { font-family: system-ui, -apple-system, sans-serif; line-height: 1.5; }
  .min-h-screen { min-height: 100vh; }
  .flex-layout { display: flex; }
  .flex-grow { flex-grow: 1; }
  .bg-gray-900 { background-color: #111827; }
  .bg-gray-800 { background-color: #1f2937; }
  .bg-gray-700 { background-color: #374151; }
  .text-gray-100 { color: #f3f4f6; }
  .text-gray-300 { color: #d1d5db; }
  .text-gray-400 { color: #9ca3af; }
  .container { max-width: 1200px; margin: 0 auto; }
  .mx-auto { margin-left: auto; margin-right: auto; }
  .px-4 { padding-left: 1rem; padding-right: 1rem; }
  .py-8 { padding-top: 2rem; padding-bottom: 2rem; }
  .py-4 { padding-top: 1rem; padding-bottom: 1rem; }
  .px-6 { padding-left: 1.5rem; padding-right: 1.5rem; }
  .py-2 { padding-top: 0.5rem; padding-bottom: 0.5rem; }
  .mb-4 { margin-bottom: 1rem; }
  .mb-6 { margin-bottom: 1.5rem; }
  .mb-8 { margin-bottom: 2rem; }
  .mt-4 { margin-top: 1rem; }
  .flex { display: flex; }
  .items-center { align-items: center; }
  .justify-between { justify-content: space-between; }
  .gap-2 { gap: 0.5rem; }
  .gap-4 { gap: 1rem; }
  .grid { display: grid; }
  .grid-cols-1 { grid-template-columns: repeat(1, 1fr); }
  .text-xl { font-size: 1.25rem; }
  .text-2xl { font-size: 1.5rem; }
  .text-sm { font-size: 0.875rem; }
  .font-bold { font-weight: 700; }
  .font-semibold { font-weight: 600; }
  .rounded { border-radius: 0.25rem; }
  .rounded-lg { border-radius: 0.5rem; }
  .shadow { box-shadow: 0 1px 3px rgba(0,0,0,0.1); }
  .shadow-lg { box-shadow: 0 10px 15px rgba(0,0,0,0.1); }
  .w-full { width: 100%; }
  .border { border-width: 1px; }
  .border-gray-600 { border-color: #4b5563; }
  .bg-blue-600 { background-color: #2563eb; }
  .bg-blue-700 { background-color: #1d4ed8; }
  .bg-green-600 { background-color: #16a34a; }
  .bg-yellow-600 { background-color: #ca8a04; }
  .bg-red-600 { background-color: #dc2626; }
  .text-white { color: #ffffff; }
  .hover\\:bg-blue-700:hover { background-color: #1d4ed8; }
  .cursor-pointer { cursor: pointer; }
  .list-none { list-style: none; }
  a { color: #60a5fa; text-decoration: none; }
  a:hover { text-decoration: underline; }
  .status-badge { padding: 0.25rem 0.75rem; border-radius: 9999px; font-size: 0.75rem; font-weight: 600; }
  .status-pending { background-color: #4b5563; color: #f3f4f6; }
  .status-downloading { background-color: #2563eb; color: #ffffff; }
  .status-completed { background-color: #16a34a; color: #ffffff; }
  .status-failed { background-color: #dc2626; color: #ffffff; }
  .progress-bar { height: 0.5rem; background-color: #374151; border-radius: 9999px; overflow: hidden; }
  .progress-fill { height: 100%; background-color: #2563eb; transition: width 0.3s; }

  /* Sidebar Navigation */
  .nav-sidebar {
    width: 230px;
    flex: 0 0 230px;
    background-color: #08080C;
    padding: 1.25rem 0;
    display: flex;
    flex-direction: column;
    border-right: 1px solid rgba(255, 0, 160, 0.1);
  }

  .nav-logo {
    font-size: 1.5rem;
    font-weight: 700;
    padding: 0 1.25rem 1.875rem;
    color: #f3f4f6;
  }

  .nav-item {
    padding: 0.75rem 1.25rem;
    display: flex;
    align-items: center;
    cursor: pointer;
    transition: background-color 0.2s;
    font-weight: 500;
    color: #f3f4f6;
    text-decoration: none;
  }

  .nav-item:hover {
    background-color: rgba(255, 0, 160, 0.1);
    text-decoration: none;
  }

  .nav-item.active {
    color: #FF00A0;
    background-color: rgba(255, 0, 160, 0.15);
    border-left: 3px solid #FF00A0;
  }

  .app-jellyfin .nav-sidebar { background-color: #111725; border-right-color: #30384b; }
  .app-jellyfin .nav-logo { color: #eef1fa; }
  .app-jellyfin .nav-item:hover { background-color: #242c3e; }
  .app-jellyfin .nav-item.active { color: #c7b5f4; background-color: #302a46; border-left-color: #b49aef; }
  .app-jellyfin { --color-accent-pink: #b49aef; }
  .app-jellyfin .main-content { min-width: 0; }
  .app-jellyfin button { background: #b49aef; color: #171126; padding: 11px 16px; border: 1px solid transparent; border-radius: 7px; font-size: .85rem; font-weight: 650; text-transform: none; box-shadow: none; letter-spacing: normal; transform: none; }
  .app-jellyfin button:hover { background: #c4b0f7; box-shadow: none; transform: none; }
  .app-jellyfin button:disabled { opacity: .55; cursor: default; }
  .app-jellyfin input:focus, .app-jellyfin select:focus, .app-jellyfin textarea:focus { border-color: #ac94f5; box-shadow: none; }
  .app-jellyfin :is(input, select, textarea, button, a, summary):focus-visible { outline: 3px solid #ac94f5; outline-offset: 3px; }
  .app-jellyfin .settings-section { background: #171d2b; border: 1px solid #30384b; border-radius: 11px; }
  .app-jellyfin .settings-section h3 { color: #c7b5f4; }
  .app-jellyfin .setting-input, .app-jellyfin .setting-select { min-width: 0; max-width: 100%; border: 1px solid #45506a; border-radius: 7px; background-color: #0e1420; }
  .app-jellyfin select.setting-input { appearance: auto; background-image: none; padding-right: 12px; }
  .app-jellyfin .setting-row > div { min-width: 0; }
  .app-jellyfin .toggle-checkbox { display: inline-block; position: static; width: 20px; height: 20px; opacity: 1; accent-color: #b49aef; }
  .app-jellyfin .toggle-switch input:focus-visible + .toggle-slider { outline: 3px solid #ac94f5; outline-offset: 4px; }
  .app-jellyfin input:checked + .toggle-slider { background: #b49aef; box-shadow: none; }
  .app-jellyfin .download-dir-banner { background: #171d2b; border-color: #30384b; border-radius: 9px; flex-wrap: wrap; }
  .app-jellyfin .download-dir-banner > div { min-width: 0; flex-wrap: wrap; }
  .app-jellyfin .download-dir-banner .path, .app-jellyfin .job-card p { overflow-wrap: anywhere; }
  .app-jellyfin .job-card { background: #171d2b; border: 1px solid #30384b; box-shadow: none; }
  .app-jellyfin .job-heading { gap: 16px; flex-wrap: wrap; }
  .app-jellyfin .job-heading > div { min-width: 0; }
  .app-jellyfin .status-downloading { background: #302a46; color: #d3c2ff; box-shadow: none; animation: none; }
  .app-jellyfin .progress-fill, .app-jellyfin .thick-progress-fill { background: #b49aef; box-shadow: none; }
  .app-jellyfin .history-tabs { flex-wrap: wrap; }
  .app-jellyfin .history-tabs [aria-current=page] { background: #302a46; color: #d3c2ff; }
  .app-jellyfin .form-feedback, .app-jellyfin .form-notice { padding: 14px 18px; margin: 0 0 22px; border: 1px solid #3b665b; border-radius: 9px; background: #192c2b; color: #b9e4d5; }
  .app-jellyfin .form-feedback.is-error { border-color: #87575f; background: #35222b; color: #f0bec8; }
  .app-jellyfin .download-workspace { max-width: 1000px; margin: 0 auto; }
  .app-jellyfin .download-workspace h1 { font-size: clamp(1.8rem, 3vw, 2.4rem); line-height: 1.2; margin-bottom: 14px; letter-spacing: -.025em; }
  .app-jellyfin .download-scope { color: #aeb8cb; line-height: 1.7; margin-bottom: 24px; max-width: 780px; }
  .app-jellyfin .manual-download-panel { padding: 24px; margin: 22px 0; border: 1px solid #30384b; background: #171d2b; border-radius: 12px; }
  .app-jellyfin .manual-download-panel label { display: block; margin-bottom: 8px; font-weight: 600; font-size: .86rem; }
  .app-jellyfin .manual-download-panel :is(input[type=url], textarea) { width: 100%; min-width: 0; padding: 12px 14px; border: 1px solid #45506a; border-radius: 7px; background: #0e1420; color: #edf0f7; font: inherit; }
  .app-jellyfin .manual-download-panel textarea { min-height: 140px; resize: vertical; }
  .app-jellyfin .manual-download-panel .manual-start-choice { display: flex; gap: 10px; align-items: flex-start; margin: 18px 0; cursor: pointer; }
  .app-jellyfin .manual-start-choice input { flex-shrink: 0; margin-top: 3px; width: 18px; height: 18px; accent-color: #b49aef; }
  .app-jellyfin .manual-start-choice small { display: block; margin-top: 4px; color: #9eabc1; line-height: 1.6; font-weight: 400; }
  .app-jellyfin .manual-batch { border-top: 1px solid #30384b; margin-top: 26px; padding-top: 18px; }
  .app-jellyfin .manual-batch summary { cursor: pointer; color: #c7b5f4; margin-bottom: 18px; }
  .app-jellyfin .settings-scope { padding: 16px 20px; border: 1px solid #3b4257; background: #1b2232; border-radius: 9px; margin-bottom: 24px; color: #bfc9dc; line-height: 1.7; }
  @media (max-width: 768px) { .app-jellyfin .setting-input, .app-jellyfin .setting-select { width: 100%; flex-basis: auto; } .app-jellyfin .manual-download-panel { padding: 18px; } }

  .main-content {
    overflow-y: auto;
  }

  @media (max-width: 768px) {
    .flex-layout { flex-direction: column; }
    .nav-sidebar { width: 100%; flex: 0 0 auto; flex-direction: row; flex-wrap: wrap; padding: 8px; }
    .nav-logo { width: 100%; padding: 4px 8px 10px; }
    .main-content { padding: 16px; }
    .setting-row { flex-direction: column; gap: 12px; }
    .setting-input { width: 100%; min-width: 0; }
  }

  /* Neon Pink Download Card Styles */
  .download-card {
    background-color: #121215;
    padding: 20px;
    margin-bottom: 15px;
    border-left: 5px solid #FF00A0;
  }

  .download-card-queued {
    border-left-color: #AAAAAA;
  }

  .download-card-failed {
    border-left-color: #dc2626;
  }

  .download-card-completed {
    border-left-color: #16a34a;
  }

  .card-header {
    display: flex;
    justify-content: space-between;
    align-items: center;
  }

  .card-title {
    font-size: 1.4em;
    font-weight: bold;
  }

  .status-text-downloading {
    color: #FF00A0;
  }

  .status-text-queued {
    color: #AAAAAA;
  }

  .status-text-completed {
    color: #16a34a;
  }

  .status-text-failed {
    color: #dc2626;
  }

  .thick-progress-container {
    height: 25px;
    background-color: #08080C;
    border-radius: 4px;
    margin: 15px 0;
    position: relative;
  }

  .thick-progress-fill {
    height: 100%;
    background: linear-gradient(to right, #FF00A0, #8A00FF);
    border-radius: 4px;
    box-shadow: inset 0 0 10px rgba(255, 0, 160, 0.7);
    transition: width 0.3s;
  }

  .thick-progress-fill-gray {
    height: 100%;
    background: #222;
    border-radius: 4px;
  }

  .percentage-display {
    position: absolute;
    top: 50%;
    right: 20px;
    transform: translateY(-50%);
    font-size: 3em;
    font-weight: 900;
    color: #FF00A0;
    text-shadow: 0 0 10px #FF00A0;
  }

  .percentage-display-gray {
    color: #AAAAAA;
    text-shadow: none;
  }

  .speed-data {
    color: #00FF80;
    font-family: monospace;
    font-size: 1em;
    margin-top: 10px;
  }

  .speed-data-gray {
    color: #888;
  }

  /* Glean It Headline and Form */
  .card {
    background-color: #121215;
    padding: 30px;
    margin-bottom: 25px;
    border-radius: 4px;
    box-shadow: 0 0 10px rgba(255, 0, 160, 0.05);
  }

  .headline-section h1 {
    font-size: 3em;
    font-weight: 900;
    margin-bottom: 5px;
    color: #F0F0F0;
  }

  .glean-word {
    color: #FF00A0;
    text-shadow: 0 0 8px #FF00A0;
  }

  .url-input {
    width: 100%;
    padding: 15px 20px;
    font-size: 1.1em;
    background-color: #000000;
    color: #F0F0F0;
    border: 2px solid #222;
    border-radius: 4px;
    margin-top: 20px;
    transition: border-color 0.3s, box-shadow 0.3s;
  }

  .url-input:focus {
    outline: none;
    border-color: #FF00A0;
    box-shadow: 0 0 15px #FF00A0, 0 0 25px rgba(255, 0, 160, 0.5);
  }

  .cta-button {
    background-color: #FF00A0;
    color: #000000;
    font-weight: 900;
    font-size: 1.5em;
    padding: 15px 40px;
    border: none;
    cursor: pointer;
    text-transform: uppercase;
    border-radius: 0;
    margin-top: 20px;
    transition: background-color 0.2s, transform 0.1s;
    box-shadow: 0 0 15px #FF00A0;
  }

  .cta-button:hover {
    background-color: #FF33C7;
    transform: translateY(-2px);
  }

  .advanced-options {
    margin-top: 15px;
    font-size: 0.9em;
    color: #888;
  }

  .advanced-options summary {
    cursor: pointer;
    color: #FF00A0;
    font-weight: 500;
    padding: 8px 0;
    list-style: none;
  }

  .advanced-options summary::-webkit-details-marker {
    display: none;
  }

  .advanced-options summary::before {
    content: '▶ ';
    font-size: 0.8em;
  }

  .advanced-options[open] summary::before {
    content: '▼ ';
  }

  .advanced-options-content {
    padding: 15px;
    background: #0a0a0f;
    border: 1px solid #222;
    border-radius: 4px;
    margin-top: 10px;
  }

  .option-row {
    display: flex;
    justify-content: space-between;
    align-items: center;
    padding: 10px 0;
    border-bottom: 1px solid #1a1a1f;
  }

  .option-row:last-child {
    border-bottom: none;
  }

  .option-label {
    color: #ccc;
    font-weight: 500;
  }

  .option-select {
    padding: 8px 12px;
    background: #000;
    color: #fff;
    border: 1px solid #333;
    border-radius: 4px;
    min-width: 150px;
  }

  .option-select:focus {
    outline: none;
    border-color: #FF00A0;
  }

  .option-checkbox {
    width: 18px;
    height: 18px;
    accent-color: #FF00A0;
  }

  /* Settings Page Styles */
  .settings-section {
    background-color: #121215;
    padding: 25px;
    margin-bottom: 20px;
    border-radius: 4px;
    border-left: 3px solid #FF00A0;
  }

  .settings-section h3 {
    font-size: 1.3em;
    font-weight: 700;
    margin-bottom: 15px;
    color: #FF00A0;
  }

  .setting-row {
    display: flex;
    justify-content: space-between;
    align-items: center;
    padding: 12px 0;
    border-bottom: 1px solid #222;
  }

  .setting-row:last-child {
    border-bottom: none;
  }

  .setting-label {
    font-weight: 500;
    color: #F0F0F0;
  }

  .setting-description {
    font-size: 0.85em;
    color: #888;
    margin-top: 4px;
  }

  .setting-input {
    padding: 10px 15px;
    background-color: #000000;
    color: #F0F0F0;
    border: 2px solid #222;
    border-radius: 4px;
    font-size: 1em;
    min-width: 200px;
    transition: border-color 0.3s;
  }

  .setting-input:focus {
    outline: none;
    border-color: #FF00A0;
  }

  .setting-input:disabled {
    background-color: #0a0a0a;
    color: #666;
    cursor: not-allowed;
  }

  .setting-select {
    padding: 10px 15px;
    background-color: #000000;
    color: #F0F0F0;
    border: 2px solid #222;
    border-radius: 4px;
    font-size: 1em;
    min-width: 200px;
    cursor: pointer;
  }

  .setting-select:focus {
    outline: none;
    border-color: #FF00A0;
  }

  .theme-option {
    display: flex;
    align-items: center;
    gap: 10px;
    padding: 8px 12px;
    cursor: pointer;
    border-radius: 4px;
    transition: background-color 0.2s;
  }

  .theme-option:hover {
    background-color: rgba(255, 0, 160, 0.1);
  }

  .theme-swatch {
    width: 30px;
    height: 30px;
    border-radius: 4px;
    border: 2px solid #333;
  }

  .theme-swatch-neon {
    background: linear-gradient(135deg, #FF00A0, #8A00FF);
  }

  .theme-swatch-dark {
    background: linear-gradient(135deg, #333, #111);
  }

  .theme-swatch-ocean {
    background: linear-gradient(135deg, #0077B6, #00B4D8);
  }

  .settings-note {
    background-color: rgba(255, 0, 160, 0.1);
    padding: 15px;
    border-radius: 4px;
    font-size: 0.9em;
    color: #FF00A0;
    margin-top: 20px;
  }

  /* Download Directory Info Banner */
  .download-dir-banner {
    background-color: #1a1a1f;
    border: 1px solid #2a2a32;
    border-radius: 4px;
    padding: 12px 20px;
    margin-bottom: 20px;
    font-size: 0.9em;
    color: #999;
    display: flex;
    justify-content: space-between;
    align-items: center;
    gap: 16px;
  }

  .download-dir-banner .label {
    color: #666;
    font-weight: 500;
  }

  .download-dir-banner .path {
    color: #ccc;
    font-family: monospace;
    font-size: 0.95em;
  }

  .inline {
    display: inline;
  }
  "
}

/// Sidebar navigation component
fn sidebar(page_title: String) -> Element(a) {
  let links = case media_server.from_env() {
    Ok(media_server.Jellyfin) -> [
      sidebar_link("/subscriptions", "Your library", "Your library", page_title),
      sidebar_link("/download", "Download", "Download a video", page_title),
      sidebar_link("/queue", "Queue", "Download queue", page_title),
      sidebar_link("/history", "History", "History", page_title),
      sidebar_link("/settings", "Settings", "Advanced settings", page_title),
    ]
    _ -> [
      sidebar_link("/download", "Download", "Download", page_title),
      sidebar_link("/queue", "Queue", "Queue", page_title),
      sidebar_link(
        "/subscriptions",
        "Subscriptions",
        "Subscriptions",
        page_title,
      ),
      sidebar_link("/history", "History", "History", page_title),
      sidebar_link("/settings", "Settings", "Settings", page_title),
    ]
  }
  nav([class("nav-sidebar")], [
    div([class("nav-logo")], [text(app_name())]),
    ..links
  ])
}

fn app_name() -> String {
  case media_server.from_env() {
    Ok(media_server.Jellyfin) -> "Video Puller"
    _ -> "GleanDown"
  }
}

fn sidebar_link(
  path: String,
  name: String,
  label: String,
  page_title: String,
) -> Element(a) {
  let item_class = case page_title == name {
    True -> "nav-item active"
    False -> "nav-item"
  }
  a([href(path), class(item_class)], [text(label)])
}

/// Open folder button component
pub fn open_folder_button() -> Element(a) {
  form(
    [
      attribute("action", "/open-folder"),
      attribute("method", "POST"),
      class("inline"),
    ],
    [
      button(
        [
          type_("submit"),
          class("px-4 py-2 font-semibold text-sm rounded"),
          case media_server.from_env() {
            Ok(media_server.Jellyfin) -> attribute("data-theme", "jellyfin")
            _ ->
              attribute(
                "style",
                "background-color: #FF00A0; color: #000000; box-shadow: 0 0 10px #FF00A0;",
              )
          },
        ],
        [text("Open Folder")],
      ),
    ],
  )
}

/// Download directory info banner with open folder button
pub fn download_dir_info(output_directory: String) -> Element(a) {
  div([class("download-dir-banner")], [
    div([class("flex items-center gap-2")], [
      span([class("label")], [text("Downloads saved to:")]),
      span([class("path")], [text(output_directory)]),
    ]),
    open_folder_button(),
  ])
}

/// Dashboard page content
pub type FormNotice {
  FormNotice(is_error: Bool, message: String)
}

pub type DownloadDraft {
  DownloadDraft(url: String, urls: String, start_youtube: Bool)
}

pub fn dashboard_page(
  jobs: List(VideoJob),
  output_directory: String,
) -> Element(a) {
  dashboard_page_with_feedback(
    jobs,
    output_directory,
    DownloadDraft("", "", True),
    None,
  )
}

pub fn dashboard_page_with_feedback(
  jobs: List(VideoJob),
  output_directory: String,
  draft: DownloadDraft,
  notice: Option(FormNotice),
) -> Element(a) {
  case media_server.from_env() {
    Ok(media_server.Jellyfin) ->
      jellyfin_download_page(jobs, output_directory, draft, notice)
    _ ->
      div([], [
        form_notice(notice),
        download_dir_info(output_directory),
        glean_it_form(draft),
        job_list(jobs),
      ])
  }
}

fn form_notice(notice: Option(FormNotice)) -> Element(a) {
  case notice {
    None -> div([], [])
    Some(FormNotice(is_error, message)) ->
      p(
        [
          class(
            "form-feedback"
            <> case is_error {
              True -> " is-error"
              False -> ""
            },
          ),
          attribute("role", case is_error {
            True -> "alert"
            False -> "status"
          }),
        ],
        [text(message)],
      )
  }
}

fn jellyfin_download_page(
  jobs: List(VideoJob),
  output_directory: String,
  draft: DownloadDraft,
  notice: Option(FormNotice),
) -> Element(a) {
  let has_error = case notice {
    Some(FormNotice(True, _)) -> True
    _ -> False
  }
  div([class("download-workspace")], [
    h1([], [text("Download a video")]),
    p([class("download-scope")], [
      text("YouTube links are saved in "),
      a([href("/subscriptions")], [text("Your library")]),
      text(" with your subscriptions. Other supported video links use the "),
      a([href("/queue")], [text("Download queue")]),
      text(" and the options in "),
      a([href("/settings")], [text("Advanced settings")]),
      text("."),
    ]),
    form_notice(notice),
    download_dir_info(output_directory),
    div([class("manual-download-panel")], [
      form([attribute("action", "/jobs"), attribute("method", "POST")], [
        label([attribute("for", "manual-url")], [text("Video URL")]),
        input([
          type_("url"),
          name("url"),
          attribute("id", "manual-url"),
          placeholder("https://www.youtube.com/watch?v=…"),
          attribute("required", ""),
          attribute("value", draft.url),
          attribute("autocomplete", "off"),
          attribute("spellcheck", "false"),
          attribute("aria-invalid", case has_error && draft.urls == "" {
            True -> "true"
            False -> "false"
          }),
        ]),
        manual_youtube_start("manual-start-youtube", draft.start_youtube),
        button([type_("submit")], [text("Download video")]),
      ]),
      details(
        [
          class("manual-batch"),
          case draft.urls != "" {
            True -> attribute("open", "")
            False -> attribute("data-default-open", "false")
          },
        ],
        [
          summary([], [text("Download several videos")]),
          form(
            [attribute("action", "/jobs/batch"), attribute("method", "POST")],
            [
              label([attribute("for", "manual-urls")], [
                text("Video URLs, one per line"),
              ]),
              textarea(
                [
                  name("urls"),
                  attribute("id", "manual-urls"),
                  attribute("rows", "7"),
                  attribute("required", ""),
                  attribute("spellcheck", "false"),
                  attribute("aria-invalid", case has_error && draft.urls != "" {
                    True -> "true"
                    False -> "false"
                  }),
                ],
                draft.urls,
              ),
              manual_youtube_start("batch-start-youtube", draft.start_youtube),
              button([type_("submit")], [text("Download videos")]),
            ],
          ),
        ],
      ),
    ]),
    case jobs {
      [] -> div([], [])
      _ ->
        div([], [
          h2([class("text-xl mb-4")], [text("Recent requests")]),
          job_list(list.take(jobs, 8)),
        ])
    },
    case has_error {
      True ->
        script(
          [],
          "const invalidField = document.querySelector('.download-workspace [aria-invalid=true]'); if (invalidField) invalidField.focus();",
        )
      False -> div([], [])
    },
  ])
}

fn manual_youtube_start(id: String, checked: Bool) -> Element(a) {
  label([class("manual-start-choice"), attribute("for", id)], [
    input([
      type_("checkbox"),
      name("start_downloads"),
      attribute("id", id),
      attribute("value", "true"),
      case checked {
        True -> attribute("checked", "")
        False -> attribute("data-unchecked", "true")
      },
    ]),
    span([], [
      text("Start automatic downloads for YouTube"),
      html.small([], [
        text(
          "Checking this starts or resumes automatic downloads for all your saved YouTube channels. Leaving it unchecked keeps your current YouTube schedule; other video links still enter the queue.",
        ),
      ]),
    ]),
  ])
}

/// Queue page content, refreshed while pending or active downloads remain.
pub fn queue_page(jobs: List(VideoJob)) -> Element(a) {
  let has_work =
    list.any(jobs, fn(job) {
      case job.status {
        Pending | Downloading(_) -> True
        _ -> False
      }
    })

  div([], [
    page_heading("Download Queue"),
    case media_server.from_env() {
      Ok(media_server.Jellyfin) ->
        p([class("download-scope")], [
          text(
            "Queued and active downloads from other sites appear here. Follow YouTube downloads in ",
          ),
          a([href("/subscriptions")], [text("Your library")]),
          text("."),
        ])
      _ -> div([], [])
    },
    queue_list(jobs),
    // Auto-refresh script when there are active downloads
    case has_work {
      True -> script([], "setTimeout(function() { location.reload(); }, 3000);")
      False -> div([], [])
    },
  ])
}

/// History page content - shows completed and failed jobs with filters
pub fn history_page(
  jobs: List(VideoJob),
  filter: String,
  output_directory: String,
) -> Element(a) {
  div([], [
    page_heading("Download History"),
    download_dir_info(output_directory),
    filter_tabs(filter),
    history_list(jobs, filter),
  ])
}

fn page_heading(title: String) -> Element(a) {
  case media_server.from_env() {
    Ok(media_server.Jellyfin) ->
      h1([class("text-2xl font-bold mb-6")], [text(title)])
    _ -> h2([class("text-2xl font-bold mb-6")], [text(title)])
  }
}

/// Glean It form with neon pink design
fn glean_it_form(draft: DownloadDraft) -> Element(a) {
  div([class("card headline-section")], [
    h1([], [
      span([class("glean-word")], [text("GLEAN:")]),
      text(" ZERO-FRICTION VIDEO DELIVERY"),
    ]),
    // Single URL form
    form(
      [
        attribute("action", "/jobs"),
        attribute("method", "POST"),
        class("download-form"),
      ],
      [
        input([
          type_("text"),
          name("url"),
          attribute("value", draft.url),
          placeholder("Paste Video URL Here"),
          class("url-input"),
          attribute("required", ""),
        ]),
        advanced_options_section(),
        button(
          [
            type_("submit"),
            class("cta-button"),
          ],
          [text("DOWNLOAD NOW")],
        ),
      ],
    ),
    // Batch URL form
    batch_url_form(draft.urls),
  ])
}

/// Batch URL upload form - one URL per line
fn batch_url_form(urls: String) -> Element(a) {
  details(
    [
      class("advanced-options"),
      attribute("style", "margin-top: 25px;"),
      case urls != "" {
        True -> attribute("open", "")
        False -> attribute("data-collapsed", "true")
      },
    ],
    [
      summary([], [text("Batch Download (Multiple URLs)")]),
      div([class("advanced-options-content")], [
        form(
          [
            attribute("action", "/jobs/batch"),
            attribute("method", "POST"),
          ],
          [
            html.textarea(
              [
                name("urls"),
                class("url-input"),
                attribute("rows", "8"),
                attribute("required", ""),
                placeholder(
                  "Paste multiple URLs here, one per line:\nhttps://youtube.com/watch?v=abc123\nhttps://youtube.com/watch?v=xyz789\n...",
                ),
                attribute(
                  "style",
                  "width: 100%; resize: vertical; font-family: monospace;",
                ),
              ],
              urls,
            ),
            p(
              [
                class("text-sm text-gray-400"),
                attribute("style", "margin-top: 10px;"),
              ],
              [
                text(
                  "Each line should contain one video URL. Empty lines will be skipped.",
                ),
              ],
            ),
            button(
              [
                type_("submit"),
                class("cta-button"),
                attribute("style", "margin-top: 15px;"),
              ],
              [text("DOWNLOAD ALL")],
            ),
          ],
        ),
      ]),
    ],
  )
}

/// Advanced options expandable section
pub fn advanced_options_section() -> Element(a) {
  details([class("advanced-options")], [
    summary([], [text("Advanced Options")]),
    div([class("advanced-options-content")], [
      // Quality selection
      div([class("option-row")], [
        label([class("option-label")], [text("Video Quality")]),
        select([name("quality"), class("option-select")], [
          option([attribute("value", "best")], "Best Available"),
          option([attribute("value", "1080")], "1080p"),
          option([attribute("value", "720")], "720p"),
          option([attribute("value", "480")], "480p"),
          option([attribute("value", "360")], "360p"),
        ]),
      ]),
      // Audio only option
      div([class("option-row")], [
        label([class("option-label")], [text("Audio Only")]),
        input([
          type_("checkbox"),
          name("audio_only"),
          class("option-checkbox"),
          attribute("value", "true"),
        ]),
      ]),
      // Playlist handling
      div([class("option-row")], [
        label([class("option-label")], [text("Download Playlist")]),
        select([name("playlist"), class("option-select")], [
          option([attribute("value", "single")], "Single Video Only"),
          option([attribute("value", "full")], "Full Playlist"),
        ]),
      ]),
    ]),
  ])
}

/// List of video jobs
fn job_list(jobs: List(VideoJob)) -> Element(a) {
  case list.is_empty(jobs) {
    True -> empty_state()
    False ->
      ul([class("list-none grid grid-cols-1 gap-4")], list.map(jobs, job_card))
  }
}

/// Empty state when no jobs exist
fn empty_state() -> Element(a) {
  div([class("bg-gray-800 rounded-lg shadow-lg px-6 py-8 text-center")], [
    p([class("text-gray-400 text-xl mb-4")], [text("No downloads yet")]),
    p([class("subscription-library-count")], [
      text("Add a video URL above to start downloading"),
    ]),
  ])
}

/// List of pending jobs in queue
fn queue_list(jobs: List(VideoJob)) -> Element(a) {
  case list.is_empty(jobs) {
    True -> empty_queue_state()
    False ->
      ul([class("list-none grid grid-cols-1 gap-4")], list.map(jobs, job_card))
  }
}

/// Empty state when queue is empty
fn empty_queue_state() -> Element(a) {
  div([class("bg-gray-800 rounded-lg shadow-lg px-6 py-8 text-center")], [
    p([class("text-gray-400 text-xl mb-4")], [text("Queue is empty")]),
    p([class("text-gray-400")], [
      text(case media_server.from_env() {
        Ok(media_server.Jellyfin) ->
          "There are no queued or active downloads. Completed and failed requests are in History."
        _ -> "All pending downloads have been processed"
      }),
    ]),
  ])
}

/// Filter tabs for history page
fn filter_tabs(current_filter: String) -> Element(a) {
  div([class("history-tabs flex gap-2 mb-6")], [
    filter_tab("All", "all", current_filter),
    filter_tab("Completed", "completed", current_filter),
    filter_tab("Failed", "failed", current_filter),
  ])
}

/// Individual filter tab
fn filter_tab(
  label: String,
  filter_value: String,
  current_filter: String,
) -> Element(a) {
  let is_active = current_filter == filter_value
  let tab_class = case is_active {
    True -> "px-4 py-2 rounded bg-blue-600 text-white font-semibold"
    False -> "px-4 py-2 rounded bg-gray-700 text-gray-300 hover:bg-gray-600"
  }

  a(
    [
      href("/history?filter=" <> filter_value),
      class(tab_class),
      case is_active {
        True -> attribute("aria-current", "page")
        False -> attribute("data-active", "false")
      },
    ],
    [text(label)],
  )
}

/// List of history jobs
fn history_list(jobs: List(VideoJob), filter: String) -> Element(a) {
  case list.is_empty(jobs) {
    True -> empty_history_state(filter)
    False ->
      ul(
        [class("list-none grid grid-cols-1 gap-4")],
        list.map(jobs, history_card),
      )
  }
}

/// Empty state when history is empty
fn empty_history_state(filter: String) -> Element(a) {
  div([class("bg-gray-800 rounded-lg shadow-lg px-6 py-8 text-center")], [
    p([class("text-gray-400 text-xl mb-4")], [
      text(case filter {
        "completed" -> "No completed downloads yet"
        "failed" -> "No failed downloads"
        _ -> "No download history"
      }),
    ]),
    p([class("text-gray-400")], [
      text("Completed and failed downloads will appear here"),
    ]),
  ])
}

/// Individual history card component
fn history_card(job: VideoJob) -> Element(a) {
  li([class("job-card bg-gray-800 rounded-lg shadow px-6 py-4")], [
    div([class("job-heading flex items-center justify-between mb-4")], [
      div([], [
        p([class("font-semibold")], [text(truncate_url(job.url, 60))]),
        p([class("text-sm text-gray-400")], [
          text("ID: " <> job_id_to_string(job.id)),
        ]),
        case job.path {
          option.Some(path) ->
            div([class("mt-2")], [
              p([class("text-sm text-gray-400")], [text("File: " <> path)]),
              show_in_folder_button(path),
            ])
          option.None -> div([], [])
        },
      ]),
      div([class("flex items-center gap-4")], [
        status_badge(job.status),
        case job.status {
          Failed(_) -> retry_button(job.url)
          _ -> div([], [])
        },
      ]),
    ]),
    case job.status {
      Failed(reason) ->
        p([class("text-sm text-red-400 mt-2")], [text("Error: " <> reason)])
      _ -> div([], [])
    },
  ])
}

/// Re-download button for failed jobs
fn retry_button(url: String) -> Element(a) {
  form(
    [attribute("action", "/jobs"), attribute("method", "POST"), class("inline")],
    [
      input([type_("hidden"), name("url"), attribute("value", url)]),
      button(
        [
          type_("submit"),
          class(
            "px-4 py-2 bg-yellow-600 text-white rounded text-sm font-semibold hover:bg-yellow-700",
          ),
        ],
        [text("Retry")],
      ),
    ],
  )
}

/// Show in folder button for completed downloads
pub fn show_in_folder_button(file_path: String) -> Element(a) {
  form(
    [
      attribute("action", "/show-in-folder"),
      attribute("method", "POST"),
      class("inline mt-2"),
    ],
    [
      input([type_("hidden"), name("path"), attribute("value", file_path)]),
      button(
        [
          type_("submit"),
          class(
            "px-3 py-1 bg-gray-700 text-gray-300 border border-gray-600 rounded text-sm font-semibold hover:bg-gray-600",
          ),
        ],
        [text("Show in Folder")],
      ),
    ],
  )
}

/// Individual job card component
fn job_card(job: VideoJob) -> Element(a) {
  li([class("job-card bg-gray-800 rounded-lg shadow px-6 py-4")], [
    div([class("job-heading flex items-center justify-between mb-4")], [
      div([], [
        p([class("font-semibold")], [text(truncate_url(job.url, 60))]),
        p([class("text-sm text-gray-400")], [
          text("ID: " <> job_id_to_string(job.id)),
        ]),
      ]),
      status_badge(job.status),
    ]),
    progress_section(job.status),
  ])
}

/// Truncate a URL for display
fn truncate_url(url: String, max_len: Int) -> String {
  case max_len {
    n if n < 0 -> url
    _ -> {
      let len = string.length(url)
      case len > max_len {
        True -> string.slice(url, 0, max_len - 3) <> "..."
        False -> url
      }
    }
  }
}

/// Status badge component
fn status_badge(status: VideoStatus) -> Element(a) {
  let #(status_text, badge_class) = case status {
    Pending -> #("Pending", "status-badge status-pending")
    Downloading(progress) -> #(
      "Downloading " <> int.to_string(progress) <> "%",
      "status-badge status-downloading",
    )
    Completed -> #("Completed", "status-badge status-completed")
    Failed(_reason) -> #("Failed", "status-badge status-failed")
  }

  span([class(badge_class)], [text(status_text)])
}

/// Progress bar section based on status
fn progress_section(status: VideoStatus) -> Element(a) {
  case status {
    Downloading(progress) ->
      div([class("progress-bar")], [
        div(
          [
            class("progress-fill"),
            attribute("style", "width: " <> int.to_string(progress) <> "%"),
          ],
          [],
        ),
      ])
    Failed(reason) ->
      p([class("text-sm text-red-400 mt-2")], [text("Error: " <> reason)])
    _ -> div([], [])
  }
}

/// Settings page content - now with editable download configuration
pub fn settings_page(
  config: ytdlp.DownloadConfig,
  ytdlp_version: String,
) -> Element(a) {
  settings_page_with_feedback(config, ytdlp_version, None, None)
}

pub fn settings_page_with_feedback(
  config: ytdlp.DownloadConfig,
  ytdlp_version: String,
  draft: Option(List(#(String, String))),
  notice: Option(FormNotice),
) -> Element(a) {
  div([], [
    page_heading("Download Settings"),
    form_notice(notice),
    case media_server.from_env() {
      Ok(media_server.Jellyfin) ->
        p([class("settings-scope")], [
          text(
            "These options apply to new queued downloads from other supported sites. They do not change YouTube subscriptions or the Jellyfin library folder. Manage YouTube downloads under ",
          ),
          a([href("/subscriptions#subscription-controls")], [
            text("Your library → Schedule and advanced options"),
          ]),
          text(
            ". Jobs already queued keep the settings they were submitted with.",
          ),
        ])
      _ -> div([], [])
    },
    // Download Settings Form
    html.form([attribute("method", "POST"), attribute("action", "/settings")], [
      div([class("settings-section")], [
        html.h3([], [text("Output & Organization")]),
        // Output Directory
        div([class("setting-row")], [
          div([], [
            html.label(
              [class("setting-label"), attribute("for", "output_directory")],
              [
                text("Output Directory"),
              ],
            ),
            div([class("setting-description")], [
              text(
                "Effective download destination. Defaults to OUTPUT_DIR when configured.",
              ),
            ]),
          ]),
          input([
            type_("text"),
            class("setting-input"),
            attribute("name", "output_directory"),
            attribute("id", "output_directory"),
            attribute(
              "value",
              draft_value(draft, "output_directory", config.output_directory),
            ),
          ]),
        ]),
        // Channel Folders Toggle
        div([class("setting-row")], [
          div([], [
            html.label(
              [class("setting-label"), attribute("for", "use_channel_folders")],
              [
                text("Organize by Channel"),
              ],
            ),
            div([class("setting-description")], [
              text("Create subfolders for each channel"),
            ]),
          ]),
          div([class("toggle-container")], [
            input(
              list.flatten([
                [
                  type_("checkbox"),
                  class("toggle-checkbox"),
                  attribute("name", "use_channel_folders"),
                  attribute("id", "use_channel_folders"),
                  attribute("value", "true"),
                ],
                case
                  draft_flag(
                    draft,
                    "use_channel_folders",
                    config.use_channel_folders,
                  )
                {
                  True -> [attribute("checked", "")]
                  False -> []
                },
              ]),
            ),
            html.label(
              [class("toggle-label"), attribute("for", "use_channel_folders")],
              [],
            ),
          ]),
        ]),
      ]),
      div([class("settings-section")], [
        html.h3([], [text("Quality & Format")]),
        // Format String
        div([class("setting-row")], [
          div([], [
            html.label([class("setting-label"), attribute("for", "format")], [
              text("Format Selection"),
            ]),
            div([class("setting-description")], [
              text("yt-dlp format string (e.g., 'best', 'bestvideo+bestaudio')"),
            ]),
          ]),
          input([
            type_("text"),
            class("setting-input"),
            attribute("name", "format"),
            attribute("id", "format"),
            attribute("value", draft_value(draft, "format", config.format)),
          ]),
        ]),
        // Max Filesize
        div([class("setting-row")], [
          div([], [
            html.label(
              [class("setting-label"), attribute("for", "max_filesize")],
              [
                text("Max File Size"),
              ],
            ),
            div([class("setting-description")], [
              text("Skip videos larger than this (e.g., '2G', '500M')"),
            ]),
          ]),
          input([
            type_("text"),
            class("setting-input"),
            attribute("name", "max_filesize"),
            attribute("id", "max_filesize"),
            attribute(
              "value",
              draft_value(draft, "max_filesize", config.max_filesize),
            ),
          ]),
        ]),
        // Audio Only Toggle
        div([class("setting-row")], [
          div([], [
            html.label(
              [class("setting-label"), attribute("for", "audio_only")],
              [
                text("Audio Only Mode"),
              ],
            ),
            div([class("setting-description")], [
              text("Extract audio only, no video"),
            ]),
          ]),
          div([class("toggle-container")], [
            input(
              list.flatten([
                [
                  type_("checkbox"),
                  class("toggle-checkbox"),
                  attribute("name", "audio_only"),
                  attribute("id", "audio_only"),
                  attribute("value", "true"),
                ],
                case draft_flag(draft, "audio_only", config.audio_only) {
                  True -> [attribute("checked", "")]
                  False -> []
                },
              ]),
            ),
            html.label(
              [class("toggle-label"), attribute("for", "audio_only")],
              [],
            ),
          ]),
        ]),
        // Audio Format
        div([class("setting-row")], [
          div([], [
            html.label(
              [class("setting-label"), attribute("for", "audio_format")],
              [
                text("Audio Format"),
              ],
            ),
            div([class("setting-description")], [
              text("Preferred audio format when extracting audio"),
            ]),
          ]),
          html.select(
            [
              class("setting-select"),
              attribute("name", "audio_format"),
              attribute("id", "audio_format"),
            ],
            audio_format_options(draft_value(
              draft,
              "audio_format",
              ytdlp.audio_format_to_string(config.audio_format),
            )),
          ),
        ]),
        // Allow Playlist
        div([class("setting-row")], [
          div([], [
            html.label(
              [class("setting-label"), attribute("for", "allow_playlist")],
              [
                text("Allow Playlists"),
              ],
            ),
            div([class("setting-description")], [
              text("Download entire playlists when URL points to one"),
            ]),
          ]),
          div([class("toggle-container")], [
            input(
              list.flatten([
                [
                  type_("checkbox"),
                  class("toggle-checkbox"),
                  attribute("name", "allow_playlist"),
                  attribute("id", "allow_playlist"),
                  attribute("value", "true"),
                ],
                case
                  draft_flag(draft, "allow_playlist", config.allow_playlist)
                {
                  True -> [attribute("checked", "")]
                  False -> []
                },
              ]),
            ),
            html.label(
              [class("toggle-label"), attribute("for", "allow_playlist")],
              [],
            ),
          ]),
        ]),
      ]),
      div([class("settings-section")], [
        html.h3([], [text("Performance & Rate Limiting")]),
        // Download Timeout
        div([class("setting-row")], [
          div([], [
            html.label(
              [
                class("setting-label"),
                attribute("for", "download_timeout_minutes"),
              ],
              [
                text("Download Timeout"),
              ],
            ),
            div([class("setting-description")], [
              text("Maximum time per download in minutes"),
            ]),
          ]),
          input([
            type_("number"),
            class("setting-input"),
            attribute("name", "download_timeout_minutes"),
            attribute("id", "download_timeout_minutes"),
            attribute(
              "value",
              draft_value(
                draft,
                "download_timeout_minutes",
                int.to_string(config.download_timeout_ms / 60_000),
              ),
            ),
            attribute("min", "1"),
            attribute("max", "240"),
          ]),
        ]),
        // Rate Limit Delay
        div([class("setting-row")], [
          div([], [
            html.label(
              [class("setting-label"), attribute("for", "rate_limit_delay_ms")],
              [
                text("Rate Limit Delay"),
              ],
            ),
            div([class("setting-description")], [
              text(
                "Milliseconds to wait between starting downloads (prevents rate limiting)",
              ),
            ]),
          ]),
          input([
            type_("number"),
            class("setting-input"),
            attribute("name", "rate_limit_delay_ms"),
            attribute("id", "rate_limit_delay_ms"),
            attribute(
              "value",
              draft_value(
                draft,
                "rate_limit_delay_ms",
                int.to_string(config.rate_limit_delay_ms),
              ),
            ),
            attribute("min", "0"),
            attribute("max", "10000"),
          ]),
        ]),
        // Bandwidth Limit
        div([class("setting-row")], [
          div([], [
            html.label(
              [class("setting-label"), attribute("for", "bandwidth_limit")],
              [
                text("Bandwidth Limit"),
              ],
            ),
            div([class("setting-description")], [
              text(
                "Per-download bandwidth limit (e.g., '5M' for 5MB/s, empty for unlimited)",
              ),
            ]),
          ]),
          input([
            type_("text"),
            class("setting-input"),
            attribute("name", "bandwidth_limit"),
            attribute("id", "bandwidth_limit"),
            attribute(
              "value",
              draft_value(draft, "bandwidth_limit", config.bandwidth_limit),
            ),
            attribute("placeholder", "Unlimited"),
          ]),
        ]),
      ]),
      // Submit button
      div([class("settings-actions")], [
        html.button([type_("submit"), class("btn btn-primary")], [
          text("Save Settings"),
        ]),
      ]),
    ]),
    // System Info Section
    div([class("settings-section")], [
      html.h3([], [text("System Information")]),
      div([class("setting-row")], [
        div([class("setting-label")], [text("Version")]),
        span([class("text-gray-400")], [text("1.0.0")]),
      ]),
      div([class("setting-row")], [
        div([class("setting-label")], [text("yt-dlp Version")]),
        span([class("text-gray-400")], [text(ytdlp_version)]),
      ]),
      div([class("setting-row")], [
        div([class("setting-label")], [text("Database")]),
        span([class("text-gray-400")], [text("SQLite 3.x")]),
      ]),
    ]),
  ])
}

fn draft_value(
  draft: Option(List(#(String, String))),
  key: String,
  fallback: String,
) -> String {
  case draft {
    None -> fallback
    Some(values) -> list.key_find(values, key) |> result.unwrap(fallback)
  }
}

fn draft_flag(
  draft: Option(List(#(String, String))),
  key: String,
  fallback: Bool,
) -> Bool {
  case draft {
    None -> fallback
    Some(values) ->
      list.any(values, fn(pair) {
        pair.0 == key && list.contains(["true", "1", "on", "yes"], pair.1)
      })
  }
}

fn audio_format_options(selected: String) -> List(Element(a)) {
  let formats = [
    #("best", "Best Available"),
    #("mp3", "MP3"),
    #("aac", "AAC"),
    #("opus", "Opus"),
  ]
  let choices =
    list.map(formats, fn(format) {
      option(
        [attribute("value", format.0), selected_attr(selected == format.0)],
        format.1,
      )
    })
  case list.any(formats, fn(format) { format.0 == selected }) {
    True -> choices
    False -> [
      option(
        [attribute("value", selected), attribute("selected", "")],
        "Unsupported value: " <> selected,
      ),
      ..choices
    ]
  }
}

/// Error page for 404 and other errors
pub fn error_page(code: Int, message: String) -> Element(a) {
  div([class("text-center py-8")], [
    h2([class("text-2xl font-bold mb-4")], [
      text(int.to_string(code) <> " - " <> message),
    ]),
    p([class("text-gray-400 mb-6")], [text("Something went wrong.")]),
    a([href("/"), class("text-blue-400")], [text("← Back to Dashboard")]),
  ])
}

// =============================================================================
// Subscription Templates
// =============================================================================

/// Metadata used to render one YouTube-style card. Optional source fields stay
/// absent when the database or cached metadata does not contain them.
pub type FeedCard {
  FeedCard(
    video: SeenVideo,
    plex_url: Option(String),
    description: Option(String),
    view_count: Option(Int),
  )
}

/// Subscriptions page content
pub fn subscriptions_page(
  config: SubscriptionConfig,
  status: SubscriptionStatus,
  library_dir: String,
  settings: Settings,
  ytdlp_version: String,
  plex_url: Option(String),
  progress: List(Snapshot),
  library_count: Int,
  watched_count: Option(Int),
) -> Element(a) {
  div([], [
    div([class("subscriptions-title-row")], [
      h2([class("text-2xl font-bold mb-4")], [text("YouTube Subscriptions")]),
      a(
        [
          href("#subscription-settings"),
          class("settings-jump-link"),
          attribute(
            "onclick",
            "document.getElementById('subscription-controls').open = true",
          ),
        ],
        [text("Settings")],
      ),
    ]),
    details(
      [
        class("subscription-controls"),
        attribute("id", "subscription-controls"),
      ],
      [
        summary([], [text("Settings and channels")]),
        div([class("subscription-controls-body")], [
          div([class("settings-section")], [
            html.h3([], [text("Library")]),
            p([class("text-gray-400")], [
              text("Downloaded videos are written by ytdl-sub to: "),
              span([class("path")], [text(library_dir)]),
            ]),
            p([class("text-sm text-gray-400 mt-2")], [
              text(
                "Add public YouTube channels, playlists or video URLs below, or import your Google Takeout subscriptions. Each channel becomes a show in "
                <> media_server_name()
                <> ". The upload age limit applies to both poll passes; 0 allows all available history. Independent channels run in parallel up to the configured worker count. Downloads use anonymous requests unless a local YouTube session is configured.",
              ),
            ]),
            channel_add_form(),
            channel_import_form(),
            case plex_url {
              Some(url) ->
                p([class("text-sm mt-2")], [
                  a(
                    [
                      href(url),
                      attribute("target", "_blank"),
                      attribute("rel", "noopener noreferrer"),
                    ],
                    [
                      text(case media_server.from_env() {
                        Ok(media_server.Jellyfin) -> "Open Jellyfin"
                        _ -> "Open YouTube library in Plex"
                      }),
                    ],
                  ),
                ])
              None -> div([], [])
            },
          ]),
          subscription_settings_form(config, settings),
        ]),
      ],
    ),
    // Status stays lightweight; the rich media grid loads independently.
    subscription_live_fragment(status, progress, library_count),
    case watched_count {
      Some(count) ->
        p([class("text-sm")], [
          text(
            int.to_string(count)
            <> " videos observed watched end to end in the last 90 days.",
          ),
        ])
      None -> text("")
    },
    subscription_feed_placeholder(library_count),
    div([class("watched-cleanup-note")], [
      p([], [
        text(
          "Settings: "
          <> int.to_string(settings.days)
          <> " day upload window (0 = unlimited) · "
          <> int.to_string(settings.workers)
          <> " workers · restricted videos "
          <> case settings.skip_restricted {
            True -> "skipped"
            False -> "included"
          }
          <> " · yt-dlp "
          <> ytdlp_version,
        ),
      ]),
      case watched_count, subscription_window.enabled(settings.days) {
        Some(_), _ ->
          p([], [
            text(
              "Completed videos leave Plex after playback and are reconciled during subscription checks.",
            ),
          ])
        None, True -> text("")
        None, False -> p([], [text(watched_cleanup_note())])
      },
    ]),
    script([], subscription_live_refresh_script()),
  ])
}

fn media_server_name() -> String {
  case media_server.from_env() {
    Ok(media_server.Plex) -> "Plex"
    Ok(media_server.Jellyfin) -> "Jellyfin"
    Error(_) -> "your media server"
  }
}

pub fn watched_cleanup_note() -> String {
  let behavior = case media_server.from_env() {
    Ok(media_server.Jellyfin) ->
      case jellyfin.delete_watched_enabled() {
        False -> "Automatic watched-video deletion is off."
        True ->
          "Watched videos for your configured Jellyfin user are deleted during reconciliation. Active playback and in-progress videos are protected."
      }
    _ ->
      "Watched-video cleanup runs from the configured Plex library during reconciliation."
  }
  behavior
  <> " Deleted YouTube IDs are kept in the durable archive so those videos are not downloaded again."
}

pub fn channel_import_form() -> Element(a) {
  form(
    [
      class("channel-import-form"),
      attribute("action", "/subscriptions/channels"),
      attribute("method", "POST"),
    ],
    [
      html.h3([], [text("Sync desired channel list")]),
      p([class("text-sm text-gray-400")], [
        text(
          "Paste the complete channel list you want to keep, using copied YouTube subscriptions or lines such as Label = https://www.youtube.com/@handle. This replaces the desired list and triggers reconciliation immediately; removed channels are stopped before the replacement poll and their library data is retired by the app.",
        ),
      ]),
      textarea(
        [
          name("channel_text"),
          attribute("rows", "7"),
          attribute("required", ""),
          placeholder(
            "Channel name\n@channelhandle•12.3K subscribers\nSubscribed",
          ),
          attribute("aria-label", "Channel list to import"),
        ],
        "",
      ),
      button([type_("submit")], [text("Sync channel list")]),
    ],
  )
}

fn channel_add_form() -> Element(a) {
  form(
    [
      class("channel-add-form"),
      attribute("action", "/subscriptions/channels/add"),
      attribute("method", "POST"),
    ],
    [
      html.h3([], [text("Add one channel")]),
      p([class("text-sm text-gray-400")], [
        text(
          "Add a single channel, playlist, or video URL to the desired list. This addition remains when you add more channels later.",
        ),
      ]),
      input([
        type_("url"),
        name("channel_url"),
        placeholder("https://www.youtube.com/@channel"),
        attribute("required", ""),
        attribute("aria-label", "YouTube URL"),
      ]),
      input([
        type_("text"),
        name("channel_label"),
        placeholder("Optional display name"),
        attribute("aria-label", "Optional channel display name"),
      ]),
      button([type_("submit")], [text("Add channel")]),
    ],
  )
}

pub fn channel_import_result(
  added: Int,
  removed: Int,
  found: Int,
) -> Element(a) {
  div([class("settings-section")], [
    html.h2([], [text("Channel import complete")]),
    p([], [
      text(
        "Desired list saved: "
        <> int.to_string(found)
        <> " channel(s), with "
        <> int.to_string(added)
        <> " new and "
        <> int.to_string(removed)
        <> " removed. Reconciliation starts immediately, stopping old-channel work before the replacement poll; removed channels are retired by the app.",
      ),
    ]),
    p([class("mt-4")], [
      a([href("/subscriptions")], [text("Return to subscriptions")]),
    ]),
  ])
}

pub fn subscription_live_refresh_script() -> String {
  "
  (function(){
    const live = document.getElementById('subscription-live');
    let feed = document.getElementById('subscription-feed');
    if (!live || !feed) return;
    let liveInFlight = false;
    let feedInFlight = false;
    let feedUpdatedAt = 0;
    const preserveOpenDetails = (root, selector, attributeName) => Array.from(root.querySelectorAll(selector))
      .filter((item) => item.open)
      .map((item) => item.getAttribute(attributeName));
    const restoreOpenDetails = (root, selector, attributeName, keys) => {
      for (const item of root.querySelectorAll(selector)) {
        if (keys.includes(item.getAttribute(attributeName))) item.open = true;
      }
    };
    const refreshFeed = async () => {
      if (feedInFlight) return;
      feedInFlight = true;
      try {
        const response = await fetch('/subscriptions/feed', { headers: { 'Accept': 'text/html' }, cache: 'no-store' });
        if (!response.ok) return;
        const html = await response.text();
        const fragment = new DOMParser().parseFromString(html, 'text/html');
        const fresh = fragment.getElementById('subscription-feed');
        if (fresh) {
          const openDescriptions = preserveOpenDetails(feed, '[data-feed-details]', 'data-feed-details');
          feed.replaceWith(fresh);
          feed = fresh;
          feedUpdatedAt = Date.now();
          restoreOpenDetails(feed, '[data-feed-details]', 'data-feed-details', openDescriptions);
        }
      } catch (_) {
      } finally {
        feedInFlight = false;
      }
    };
    const refreshLive = async () => {
      if (liveInFlight) return;
      liveInFlight = true;
      try {
        const response = await fetch('/subscriptions/live', { headers: { 'Accept': 'text/html' }, cache: 'no-store' });
        if (!response.ok) return;
        const html = await response.text();
        const fragment = new DOMParser().parseFromString(html, 'text/html');
        const fresh = fragment.getElementById('subscription-live');
        if (fresh) {
          const openDetails = preserveOpenDetails(live, '[data-live-details]', 'data-live-details');
          live.innerHTML = fresh.innerHTML;
          live.setAttribute('data-completed-count', fresh.getAttribute('data-completed-count') || '0');
          restoreOpenDetails(live, '[data-live-details]', 'data-live-details', openDetails);
          const freshCount = live.getAttribute('data-completed-count');
          if (freshCount !== feed.getAttribute('data-completed-count')
              || feed.getAttribute('data-feed-loaded') !== 'true'
              || Date.now() - feedUpdatedAt >= 60000) refreshFeed();
        }
      } catch (_) {
      } finally {
        liveInFlight = false;
      }
    };
    refreshFeed();
    window.setInterval(refreshLive, 4000);
  })();
  "
}

pub fn subscription_live_fragment(
  status: SubscriptionStatus,
  progress: List(Snapshot),
  library_count: Int,
) -> Element(a) {
  div(
    [
      attribute("id", "subscription-live"),
      attribute("data-completed-count", int.to_string(library_count)),
    ],
    [
      subscription_status_banner(status),
      p([class("text-gray-400")], [
        text(
          int.to_string(library_count) <> " completed videos in your library.",
        ),
      ]),
      subscription_progress_summary(progress, status.is_polling),
    ],
  )
}

/// Compact shell for the rich feed, loaded separately so metadata and library
/// traversal cannot delay navigation or the four-second status refresh.
pub fn subscription_feed_placeholder(library_count: Int) -> Element(a) {
  div(
    [
      attribute("id", "subscription-feed"),
      attribute("data-completed-count", int.to_string(library_count)),
      attribute("data-feed-loaded", "false"),
    ],
    [p([class("text-gray-400")], [text("Loading latest videos…")])],
  )
}

/// Rich feed response, refreshed only when the completed-video count changes.
pub fn subscription_feed_fragment(
  videos: List(FeedCard),
  library_count: Int,
) -> Element(a) {
  div(
    [
      attribute("id", "subscription-feed"),
      attribute("data-completed-count", int.to_string(library_count)),
      attribute("data-feed-loaded", "true"),
    ],
    [subscription_feed_list(videos)],
  )
}

pub fn subscription_progress_summary(
  progress: List(Snapshot),
  poll_running: Bool,
) -> Element(a) {
  // Progress snapshots survive restarts. When the manager is idle, a saved
  // running/queued row describes work interrupted by a previous process, not
  // current activity. Mark those rows stale in this view without changing the
  // durable snapshot files.
  let progress = case poll_running {
    True -> progress
    False ->
      list.map(progress, fn(snapshot) {
        case snapshot.status {
          "running" | "queued" -> Snapshot(..snapshot, status: "stale")
          _ -> snapshot
        }
      })
  }
  case list.is_empty(progress) {
    True -> div([], [])
    False -> {
      let attrs = [
        class("poll-progress"),
        attribute("data-live-details", "poll-progress"),
        attribute("data-default-open", "false"),
      ]
      details(attrs, [
        summary([class("poll-progress-summary")], [
          span([class("font-semibold")], [text("Live Poll Progress")]),
          span([class("text-sm text-gray-400")], [
            text(progress_overview(progress, poll_running)),
          ]),
        ]),
        phase_progress("Recent uploads", "recent", progress),
        phase_progress("Backfill check", "backfill", progress),
        phase_progress("Complete upload window", "window", progress),
        phase_progress("Shorts archive", "shorts", progress),
      ])
    }
  }
}

fn progress_overview(progress: List(Snapshot), poll_running: Bool) -> String {
  let active =
    list.filter(progress, fn(snapshot) { snapshot.status == "running" })
  let queued =
    list.filter(progress, fn(snapshot) { snapshot.status == "queued" })
  case poll_running {
    True ->
      int.to_string(list.length(active))
      <> " active · "
      <> int.to_string(list.length(queued))
      <> " queued"
    False -> {
      let interrupted =
        list.length(
          list.filter(progress, fn(snapshot) { snapshot.status == "stale" }),
        )
      case interrupted > 0 {
        True ->
          int.to_string(interrupted) <> " interrupted · poll is not running"
        False -> "Poll is not running"
      }
    }
  }
}

fn phase_progress(
  label: String,
  phase: String,
  progress: List(Snapshot),
) -> Element(a) {
  let snapshots =
    list.filter(progress, fn(snapshot) { snapshot.phase == phase })
  case list.is_empty(snapshots) {
    True -> div([], [])
    False -> {
      let total = case list.first(snapshots) {
        Ok(snapshot) -> snapshot.phase_total
        Error(_) -> 0
      }
      let active =
        list.filter(snapshots, fn(snapshot) { snapshot.status == "running" })
      let queued =
        list.filter(snapshots, fn(snapshot) { snapshot.status == "queued" })
      let finished =
        list.filter(snapshots, fn(snapshot) {
          snapshot.status == "completed"
          || snapshot.status == "failed"
          || snapshot.status == "stale"
        })
      let failed =
        list.filter(snapshots, fn(snapshot) {
          snapshot.status == "failed" || snapshot.status == "stale"
        })
      let failed_count = list.length(failed)
      let percent = case total > 0 {
        True -> int.clamp(list.length(finished) * 100 / total, 0, 100)
        False -> 0
      }
      div([class("poll-phase")], [
        div([class("poll-phase-heading")], [
          span([class("font-semibold")], [text(label)]),
          span([class("text-sm text-gray-400")], [
            text(
              int.to_string(list.length(finished))
              <> " / "
              <> int.to_string(total)
              <> " finished · "
              <> int.to_string(list.length(active))
              <> " active"
              <> " · "
              <> int.to_string(list.length(queued))
              <> " queued"
              <> case failed_count > 0 {
                True -> " · " <> int.to_string(failed_count) <> " failed/stale"
                False -> ""
              },
            ),
          ]),
        ]),
        div([class("progress-bar")], [
          div(
            [
              class("progress-fill"),
              attribute("style", "width: " <> int.to_string(percent) <> "%"),
            ],
            [],
          ),
        ]),
        case list.is_empty(active) {
          True -> div([], [])
          False ->
            ul(
              [class("poll-active-list")],
              list.map(active, active_channel_row),
            )
        },
      ])
    }
  }
}

fn active_channel_row(snapshot: Snapshot) -> Element(a) {
  let percent_text = case snapshot.percent {
    Some(value) -> " · " <> int.to_string(value) <> "%"
    None -> ""
  }
  li([class("poll-active-item")], [
    div([class("poll-active-heading")], [
      span([class("font-semibold")], [text(snapshot.channel)]),
      span([class("text-sm text-gray-400")], [
        text(snapshot.message <> percent_text),
      ]),
    ]),
    case snapshot.percent {
      Some(value) ->
        div([class("progress-bar")], [
          div(
            [
              class("progress-fill"),
              attribute(
                "style",
                "width: " <> int.to_string(int.clamp(value, 0, 100)) <> "%",
              ),
            ],
            [],
          ),
        ])
      None -> div([], [])
    },
  ])
}

/// Status banner showing current subscription state
fn subscription_status_banner(status: SubscriptionStatus) -> Element(a) {
  let status_text = case status.enabled, status.is_polling {
    True, True -> "Subscription downloads are running"
    True, False -> "Automatic downloads are enabled"
    False, _ -> "Automatic downloads are paused"
  }
  let status_class = case status.enabled, status.is_polling {
    True, True -> "subscription-status-dot is-running"
    True, False -> "subscription-status-dot is-enabled"
    False, _ -> "subscription-status-dot is-paused"
  }
  div([class("subscription-status-panel")], [
    div([class("subscription-status-copy")], [
      span([class(status_class)], []),
      div([], [
        p([class("subscription-status-title")], [text(status_text)]),
        p([class("subscription-status-meta")], [
          case status.last_poll_at {
            Some(ts) -> text("Last checked " <> format_timestamp(ts))
            None -> text("No poll has run yet")
          },
          case status.last_result {
            Some(result) ->
              case result.errors != [] {
                True ->
                  text(
                    " · "
                    <> int.to_string(list.length(result.errors))
                    <> " errors",
                  )
                False -> text("")
              }
            None -> text("")
          },
        ]),
      ]),
    ]),
    form(
      [
        attribute("action", "/subscriptions/poll"),
        attribute("method", "POST"),
        class("status-refresh-form"),
      ],
      [
        button([type_("submit"), class("subscription-refresh-button")], [
          text("Refresh now"),
        ]),
      ],
    ),
  ])
}

/// Subscription settings form
pub fn subscription_settings_form(
  config: SubscriptionConfig,
  settings: Settings,
) -> Element(a) {
  form(
    [
      attribute("id", "subscription-settings"),
      attribute("action", "/subscriptions/settings"),
      attribute("method", "POST"),
    ],
    [
      div([class("settings-section")], [
        html.h3([], [text("Subscription Settings")]),
        div([class("setting-row")], [
          div([], [
            label(
              [class("setting-label"), attribute("for", "subscription-days")],
              [
                text("Maximum upload age (days)"),
              ],
            ),
            div(
              [
                class("setting-description"),
                attribute("id", "subscription-days-help"),
              ],
              [
                text(
                  "Filters subscriptions by upload date. Set to 0 for unlimited history. A positive limit automatically removes older managed channel videos.",
                ),
              ],
            ),
          ]),
          input([
            type_("number"),
            class("setting-input"),
            name("days"),
            attribute("id", "subscription-days"),
            attribute("aria-describedby", "subscription-days-help"),
            attribute("required", ""),
            attribute("min", "0"),
            attribute("max", "365"),
            attribute("value", int.to_string(settings.days)),
          ]),
        ]),
        div([class("setting-row")], [
          div([], [
            label(
              [class("setting-label"), attribute("for", "subscription-workers")],
              [text("Subscription workers")],
            ),
            div([class("setting-description")], [
              text("Maximum simultaneous download workers"),
            ]),
          ]),
          input([
            type_("number"),
            class("setting-input"),
            name("workers"),
            attribute("id", "subscription-workers"),
            attribute("required", ""),
            attribute("min", "1"),
            attribute("max", "16"),
            attribute("value", int.to_string(settings.workers)),
          ]),
        ]),
        div([class("setting-row")], [
          div([], [
            label(
              [
                class("setting-label"),
                attribute("for", "subscription-skip-restricted"),
              ],
              [text("Skip restricted videos")],
            ),
            div([class("setting-description")], [
              text(
                "Skip premium-only and channel-members-only uploads. Videos without availability metadata still pass.",
              ),
            ]),
          ]),
          html.label([class("toggle-switch")], [
            input([
              type_("checkbox"),
              name("skip_restricted"),
              attribute("id", "subscription-skip-restricted"),
              attribute("value", "true"),
              case settings.skip_restricted {
                True -> attribute("checked", "")
                False -> attribute("data-unchecked", "")
              },
            ]),
            span([class("toggle-slider")], []),
          ]),
        ]),
        // Enable toggle
        div([class("setting-row")], [
          div([], [
            label(
              [class("setting-label"), attribute("for", "subscription-enabled")],
              [text("Enable Auto-Download")],
            ),
            div([class("setting-description")], [
              text(
                "Run the ytdl-sub engine over the configured channels and download new videos",
              ),
            ]),
          ]),
          html.label([class("toggle-switch")], [
            input([
              type_("checkbox"),
              name("enabled"),
              attribute("id", "subscription-enabled"),
              attribute("value", "true"),
              case config.enabled {
                True -> attribute("checked", "")
                False -> attribute("data-unchecked", "")
              },
            ]),
            span([class("toggle-slider")], []),
          ]),
        ]),
        // Poll interval
        div([class("setting-row")], [
          div([], [
            label(
              [
                class("setting-label"),
                attribute("for", "subscription-interval"),
              ],
              [text("Check Interval")],
            ),
            div([class("setting-description")], [
              text("How often to check for new videos"),
            ]),
          ]),
          select(
            [
              name("poll_interval_minutes"),
              class("setting-input"),
              attribute("id", "subscription-interval"),
            ],
            subscription_interval_options(config.poll_interval_minutes),
          ),
        ]),
      ]),
      // Save button
      div([class("mt-4")], [
        button(
          [
            type_("submit"),
            class("cta-button"),
            attribute("style", "font-size: 1.1em; padding: 12px 30px;"),
          ],
          [text("Save Settings")],
        ),
      ]),
    ],
  )
}

fn subscription_interval_options(selected: Int) -> List(Element(a)) {
  let intervals = [
    #(15, "Every 15 minutes"),
    #(30, "Every 30 minutes"),
    #(60, "Every hour"),
    #(120, "Every 2 hours"),
    #(360, "Every 6 hours"),
    #(720, "Every 12 hours"),
    #(1440, "Once daily"),
  ]
  let choices =
    list.map(intervals, fn(interval) {
      option(
        [
          attribute("value", int.to_string(interval.0)),
          selected_attr(selected == interval.0),
        ],
        interval.1,
      )
    })
  case list.any(intervals, fn(interval) { interval.0 == selected }) {
    True -> choices
    False -> [
      option(
        [
          attribute("value", int.to_string(selected)),
          attribute("selected", ""),
        ],
        case selected > 0 {
          True -> "Every " <> int.to_string(selected) <> " minutes (current)"
          False -> "Invalid saved interval — choose a new interval"
        },
      ),
      ..choices
    ]
  }
}

/// Subscription feed list showing recent downloads
pub fn subscription_feed_list(videos: List(FeedCard)) -> Element(a) {
  div([class("feed-section mt-6")], [
    div([class("feed-section-heading")], [
      html.h3([], [text("Latest Videos")]),
      span([class("text-sm text-gray-400")], [text("Newest published first")]),
    ]),
    case list.is_empty(videos) {
      True ->
        p([class("text-gray-400")], [
          text(case media_server.from_env() {
            Ok(media_server.Jellyfin) ->
              "Your completed videos will appear here. Add a channel or import your subscriptions file above; Download status shows what happens next."
            _ ->
              "No downloads recorded yet. Enable subscriptions and click Refresh Now to pull the channel list."
          }),
        ])
      False ->
        ul([class("feed-grid list-none")], list.map(videos, seen_video_card))
    },
  ])
}

/// Individual title-first video card in the YouTube-style grid.
fn seen_video_card(card: FeedCard) -> Element(a) {
  let FeedCard(video, plex_url, description, view_count) = card
  let is_jellyfin = media_server.from_env() == Ok(media_server.Jellyfin)
  // The facade supplies links from the selected media server's own index.
  // Name the destination explicitly when falling back to the online original.
  let primary_label = case is_jellyfin, plex_url {
    True, Some(_) -> "Open in Jellyfin: " <> video.title
    True, None -> "Open original on YouTube: " <> video.title
    False, _ -> "Open " <> video.title
  }
  let source_url = video_source_url(video)
  let primary_url = case plex_url {
    Some(url) -> Some(url)
    None -> source_url
  }
  let thumbnail = case video.thumbnail_url {
    Some(url) ->
      img([
        attribute("src", url),
        attribute("alt", "Thumbnail for " <> video.title),
        class("feed-thumbnail-image"),
        attribute("loading", "lazy"),
      ])
    None -> div([class("feed-thumbnail-fallback")], [text("No thumbnail")])
  }
  let thumbnail_frame =
    div([class("feed-thumbnail-frame")], [
      thumbnail,
      case video.duration_seconds {
        Some(seconds) ->
          span([class("feed-duration")], [text(format_duration(seconds))])
        None -> div([], [])
      },
    ])
  let status_text = case video.downloaded, video.skipped {
    True, _ -> "Downloaded"
    _, True -> option.unwrap(video.skip_reason, "Skipped")
    _, _ -> "Queued"
  }

  li([class("feed-card")], [
    case primary_url {
      Some(url) ->
        a(
          [
            href(url),
            class("feed-primary-link"),
            attribute("target", "_blank"),
            attribute("rel", "noopener noreferrer"),
            attribute("aria-label", primary_label),
          ],
          [thumbnail_frame],
        )
      None -> thumbnail_frame
    },
    div([class("feed-card-body")], [
      h4([class("feed-title")], [
        case primary_url {
          Some(url) ->
            a(
              [
                href(url),
                class("feed-title-link"),
                attribute("target", "_blank"),
                attribute("rel", "noopener noreferrer"),
                attribute("aria-label", primary_label),
              ],
              [text(video.title)],
            )
          None -> text(video.title)
        },
      ]),
      p([class("feed-channel")], [
        text(option.unwrap(video.channel_name, "Unknown Channel")),
      ]),
      div([class("feed-meta")], [
        case view_count {
          Some(count) if count >= 0 ->
            span([], [text(format_view_count(count) <> " views")])
          _ -> div([], [])
        },
        case video.published_at {
          Some(timestamp) -> span([], [text(format_timestamp(timestamp))])
          None -> div([], [])
        },
      ]),
      case description {
        Some(body) ->
          case string.trim(body) {
            "" -> div([], [])
            _ ->
              details(
                [
                  class("feed-description"),
                  attribute("data-feed-details", video.video_id),
                ],
                [summary([], [text("Description")]), p([], [text(body)])],
              )
          }
        _ -> div([], [])
      },
      div([class("feed-card-actions")], [
        case is_jellyfin, plex_url {
          True, Some(url) ->
            a(
              [
                href(url),
                class("feed-source-link"),
                attribute("target", "_blank"),
                attribute("rel", "noopener noreferrer"),
              ],
              [text("Open in Jellyfin ↗")],
            )
          _, _ -> div([], [])
        },
        case is_jellyfin || plex_url != None {
          True ->
            case source_url {
              Some(url) ->
                a(
                  [
                    href(url),
                    class("feed-source-link"),
                    attribute("target", "_blank"),
                    attribute("rel", "noopener noreferrer"),
                  ],
                  [
                    text(case is_jellyfin {
                      True -> "YouTube original ↗"
                      False -> "YouTube ↗"
                    }),
                  ],
                )
              None -> div([], [])
            }
          False -> div([], [])
        },
        span([class("feed-status")], [text(status_text)]),
      ]),
    ]),
  ])
}

fn video_source_url(video: SeenVideo) -> Option(String) {
  case string.starts_with(video.url, "http") {
    True -> Some(video.url)
    False ->
      case string.length(video.video_id) == 11 {
        True -> Some("https://www.youtube.com/watch?v=" <> video.video_id)
        False -> None
      }
  }
}

fn format_view_count(count: Int) -> String {
  int.to_string(count)
}

/// Format duration as human-readable string
fn format_duration(seconds: Int) -> String {
  let hours = seconds / 3600
  let remaining = seconds % 3600
  let minutes = remaining / 60
  let secs = remaining % 60

  case hours {
    h if h > 0 -> int.to_string(h) <> ":" <> pad2(minutes) <> ":" <> pad2(secs)
    _ -> int.to_string(minutes) <> ":" <> pad2(secs)
  }
}

fn pad2(n: Int) -> String {
  case n < 10 {
    True -> "0" <> int.to_string(n)
    False -> int.to_string(n)
  }
}

/// Helper to add selected attribute conditionally
fn selected_attr(is_selected: Bool) -> attribute.Attribute(a) {
  case is_selected {
    True -> attribute("selected", "")
    False -> attribute("data-not-selected", "")
  }
}

/// Format Unix timestamp to readable string
fn format_timestamp(ts: Int) -> String {
  // Simple formatting - just show relative time
  let now = get_timestamp()
  let age_seconds = now - ts

  case age_seconds {
    s if s < 60 -> "Just now"
    s if s < 3600 -> int.to_string(s / 60) <> " minutes ago"
    s if s < 86_400 -> int.to_string(s / 3600) <> " hours ago"
    s -> int.to_string(s / 86_400) <> " days ago"
  }
}

/// Get current Unix timestamp
type TimeUnit {
  Second
}

@external(erlang, "erlang", "system_time")
fn get_system_time_seconds(unit: TimeUnit) -> Int

fn get_timestamp() -> Int {
  get_system_time_seconds(Second)
}
