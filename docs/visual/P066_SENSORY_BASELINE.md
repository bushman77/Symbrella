# P-066 — Sensory reliability and temporal baseline

Preserve last_failure independently of last_error. The latter retains its
existing meaning (cleared on successful analysis). The cumulative failure
counter is unchanged; consecutive_successes resets on a processing failure
and increments only for successful analyses. Admission drops are separate
and do not reset this streak. This is not a camera availability metric.

Brain.Visual.Baseline keeps the newest 60 successful measurements in memory:
frame ID, observed/analyzed timestamps, method, luminance and change fraction.
No pixel grids, JPEGs, paths, or semantic content enter this history. The
window resets on cortex restart. At 10-second cadence a full uninterrupted
window spans 590 seconds between first and last sample, not a fixed duration.
Failures do not insert artificial measurements. Statistics use only valid
non-nil change values from the latest sampling method in the window.
Change remains the existing normalized 8x8 mean absolute difference
between successfully sampled frames; it can span failed or dropped samples.
Population standard deviation describes the retained values, not a learned
threshold. No habituation, salience, attention, recognition or memory changes.

Brain and text export show the compact summary, error category/time and
success streak; Explain inherits the same fixed turn-time rows. Historical
failure and window summaries newer than receipt are omitted. Raw failure
details are available via Cortex.status while the web projection exposes
only a category, not arbitrary nested strings or paths.

Validation (umbrella root):
    mix compile
    mix test apps/brain/test/brain/visual/baseline_test.exs apps/brain/test/brain/visual_cortex_test.exs apps/brain/test/brain/visual/frame_integrity_test.exs apps/symbrella_web/test/symbrella_web/visual_telemetry_test.exs
    mix test

Start the server with existing camera flags. Check Cortex.status and
BrainRuntime.visual_snapshot as the window fills. Inspect /brain and a
new Explain payload. Full local validation pending. Revert this commit
to roll back; no persistent schema changes.
