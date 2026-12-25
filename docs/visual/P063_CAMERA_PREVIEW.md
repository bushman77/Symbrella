# P-063 — Live camera pane in chat

Opt in on the development machine using the existing private camera URL and:
```sh
SYMBRELLA_CAMERA_PREVIEW=1 SYMBRELLA_VISION_OPENCV=1 iex -S mix phx.server
```
Open http://localhost:4000. Close other DroidCam clients before starting.
Desktop: camera left, existing chat right. Mobile: camera above chat.
No cognitive statistics, recognition, or controls were added.

In preview mode Brain.Camera owns one persistent FFmpeg connection, capped
at five output frames per second, reconnecting on transport exit or stale
stream. The browser requests the latest in-memory JPEG through a same-origin
authenticated route at up to five requests per second. Existing periodic
sensory sampling and capture_now read that same stream, retaining P-062
digest/atomic capture semantics. No separate client-to-phone stream, video
archive, new dependencies, LLM changes, or semantic processing.
Actual frame rate depends on camera/network/browser. The default still-camera
mode remains intact when SYMBRELLA_CAMERA_PREVIEW is unset. Development auth
disabled: direct localhost preview only; remote/reverse-proxied preview
requires existing WebAuth credentials and HTTPS for remote transport.
Frames are not public static files or cached. Last frame expires after 3 s.
No new upload, logging of image bytes, or memory admission.

Validation from umbrella root:
```sh
mix compile
mix test apps/brain/test/brain/camera/preview_stream_test.exs apps/symbrella_web/test/symbrella_web/camera_preview_test.exs apps/brain/test/brain/visual_cortex_test.exs apps/brain/test/brain/visual/frame_integrity_test.exs
mix test
```
Verify the pane, normal chat, one DroidCam connection, successful
Brain.Camera.capture_now/0 and Brain.Visual.Cortex.latest/0, and disconnect/
recovery. Elixir and browser validation pending. Rollback: omit the preview
flag or revert the P-063 commit.
