# P-068 — Guided sensory experiment framework

V-003 is a fixed declarative visual protocol: stationary reference, cover lens,
uncover lens, coloured object on left, same object on right. Each phase gives
10 seconds preparation and 30 seconds measurement (200 seconds total without
pauses). Follow the on-screen instructions at preparation; hold during
measurement. Best-effort browser audio: low tone preparation/end, high tone
measurement. Click Start to unlock audio. A hidden/suspended tab can miss cues;
server phase timing continues. Return to /brain to resynchronize. Pause/resume
preserves remaining duration; resume measuring only once the physical stimulus
is restored. Abort ends the run but preserves partial evidence.

The supervised Brain.Experiment.Runner is shared by the protected Brain
interface; one active run across browser tabs, latest report in memory only,
lost on restart or next start. Existing WebAuth policy applies; do not expose
an unauthenticated development instance. No autonomous stimulus control,
cognition, camera changes, dependencies or persistence. Uses existing
completed visual-feature telemetry, projects scalar fields only. Half-open UTC
observation-time windows exclude preparation/pause; late completed samples may
update closed phases, including a completed/aborted report. Monotonic duration
clock; UTC attribution assumes system wall clock does not jump during the run.
A phase with zero samples is not evidence of a sensory response. Method-separated
population statistics omit unavailable values; pixel difference may compare
frames spanning phase boundaries. Cap: 300 samples, 30 pauses, one latest run.
No raw JPEGs, paths or descriptions retained. JSON export includes protocol,
phase windows, samples and per-method summaries. No claims about recognition.

Validation from umbrella root:
    mix assets.build
    mix compile
    mix test apps/brain/test/brain/experiment/runner_test.exs apps/symbrella_web/test/symbrella_web/components/experiment_panel_test.exs
    mix test

Browser: start with existing camera flags, visit /brain. Start experiment and
verify instructions, countdowns, audio, pause/resume, abort, report export.
Switch tabs, return; verify server state continues. Keep tab visible during
stimulus protocol to avoid missing cues. Run status can be inspected in IEx
with Brain.Experiment.Runner.status(). P-067 preview-specific changes are not
included. Local compilation and runtime verification pending. Roll back by
reverting P-068 commit; no persistent schema changes.

Colour evidence: summaries/export also include mean RGB channels and 12 hue bins
(fractions of the frame, as reported by the existing OpenCV adapter). Missing
measurements are excluded rather than replaced by zeros.
