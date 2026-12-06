# P-064 — Non-overlapping chat and camera panels

Bradley observed a functioning camera feed and chat overlap in P-063.
Root cause: legacy ID-based fixed positioning in app.css overrode
the Tailwind offsets in the chat template.

The header now occupies its own grid row. The workspace contains two
sibling panels on desktop: camera (40%) and conversation (60%). The
conversation itself has an independently scrolling messages row and a
composer row. Grid minmax(0, ...) and overflow bounds prevent either
panel from expanding across its neighbor. On narrow screens, the
camera sits above the conversation. With camera disabled, conversation
fills the workspace. Camera image retains aspect ratio with object-fit:
contain. Existing DOM IDs and chat event hooks are preserved.

The endpoint's dynamic Phoenix request log level suppresses routine
successful GET /camera/preview.jpg start/stop logs only; preview HTTP
errors still log at warning. Other routes retain their normal log levels.
Telemetry remains intact. Pin bitstring sizes and group handle_info/2
clauses to remove three warnings without changing processing semantics.

After pulling, rebuild both frontend assets from umbrella root:
    mix assets.build
    mix compile
    mix test apps/symbrella_web/test/symbrella_web/camera_preview_test.exs apps/brain/test/brain/camera/preview_stream_test.exs apps/brain/test/brain/visual_cortex_test.exs apps/brain/test/brain/visual/frame_integrity_test.exs
    mix test

Restart with the P-063 camera environment flags and hard-refresh the
browser. Confirm desktop 40/60 separation, right-only composer,
independent chat scrolling, mobile stacking, camera-disabled layout,
no successful preview request log spam, and continuing OpenCV samples.
No stream, inference, recognition, persistence, or authentication changes.
Rollback: revert this isolated commit and rebuild assets.
