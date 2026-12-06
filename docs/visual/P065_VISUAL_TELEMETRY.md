# P-065 — Read-only visual sensory telemetry

Brain route: registered Visual Cortex region and live sensory diagnostic
section on /brain; also selectable via /brain/visual_cortex. Brain text
report and clipboard include the visual section. Atlas position is a
presentation coordinate; no new anatomical mask or invented connection.

BrainRuntime reads Cortex status with a 75 ms maximum call timeout and
projects numeric features, counters, backend, timestamps and status only.
No raw image, frame path, URL, or semantic identity is added. Fresh means
the last completed sample is within configured camera interval + timeout
+ 5 seconds (26 seconds with current settings), not that a camera is
necessarily connected now. Stale samples are labeled. Busy, disabled,
waiting, unavailable and samples completed after receipt are distinguished.
Global counters are runtime diagnostics, not turn-specific activation.

HomeLive captures the snapshot when accepting a user message, before
dispatching the linguistic task. The snapshot is not passed to Core, LLM,
training archive, WM or hippocampus. A completed, stopped or failed reply
retains a formatted section through the existing bounded ChatHistory
explanation payload. No image binaries. Opening Explain never queries
the live camera. Old messages and autonomous follow-ups without a
user-turn snapshot explicitly report missing historical telemetry.
No visual cognition or change to camera acquisition.

Validation (umbrella root):
    mix assets.build
    mix compile
    mix test apps/symbrella_web/test/symbrella_web/visual_telemetry_test.exs apps/symbrella_web/test/symbrella_web/components/brain_report_copy_test.exs apps/symbrella_web/test/symbrella_web/components/neural_atlas_test.exs apps/symbrella_web/test/symbrella_web/live/home_live_history_test.exs
    mix test

Live: start with the existing OpenCV and camera preview flags, visit
/brain/visual_cortex, copy full Brain report, send a message, alter the
scene, and open the earlier Explain. Compare frame IDs and timestamps.
Stop the camera and check stale/unavailable status. Elixir and browser
validation pending. Rollback: revert isolated P-065 and rebuild assets.
