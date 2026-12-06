defmodule SymbrellaWeb.VisualTelemetryTest do
  use SymbrellaWeb.ConnCase, async: true

  import Phoenix.LiveViewTest
  alias SymbrellaWeb.VisualTelemetry
  alias SymbrellaWeb.HomeLive.HTML.Modal
  alias SymbrellaWeb.Region.Registry

  defp fixture do
    %{enabled?: true, count: 4, failure_count: 0, dropped_count: 0,
      last_error: nil,
      last_features: %{frame_id: 11, observed_at_ms: 1_000, analyzed_at_ms: 1_261,
        method: :opencv_v1, mean_luminance: 0.5431, change_fraction: 0.0607,
        frame_path: "private/latest.jpg", image: <<1, 2, 3>>,
        quadrants: %{top_left: 0.6096},
        sensory_metrics: %{actual_width: 1280, actual_height: 720,
          contrast: 0.212288, edge_density: 0.024757, mean_saturation: 0.052276,
          mean_rgb: %{red: 0.552653}, hue_histogram: List.duplicate(0.01, 12)}}}
  end

  test "projects actual sample provenance and bounded scalar metrics only" do
    snapshot = VisualTelemetry.project(fixture(), 2_000)
    assert snapshot.sensory_status == :fresh
    assert snapshot.frame_id == 11
    assert snapshot.processing_ms == 261
    assert snapshot.age_ms == 1_000
    assert snapshot.actual_width == 1280
    assert snapshot.luminance == 0.5431
    assert snapshot.semantic_status == :uninterpreted
    refute snapshot.used_in_response
    refute inspect(snapshot) =~ "private/latest.jpg"
    refute Map.has_key?(snapshot, :image)
    refute Map.has_key?(snapshot, :last_features)
  end

  test "distinguishes stale, unavailable, disabled, waiting and future samples" do
    assert VisualTelemetry.project(fixture(), 28_000).sensory_status == :stale
    assert VisualTelemetry.project(fixture(), 1_200).sensory_status == :sample_not_available_at_capture
    assert VisualTelemetry.project({:error, :busy}, 2_000).sensory_status == :busy
    assert VisualTelemetry.project({:error, :unavailable}, 2_000).sensory_status == :unavailable
    assert VisualTelemetry.project(%{enabled?: false}, 2_000).sensory_status == :disabled
    assert VisualTelemetry.project(%{enabled?: true, last_features: nil}, 2_000).sensory_status == :waiting
    refute Map.has_key?(VisualTelemetry.project(fixture(), 1_200), :frame_id)
  end

  test "Explain keeps the received snapshot rather than reading current camera state" do
    snapshot = VisualTelemetry.project(fixture(), 2_000)
    payload = Modal.explain_payload_for(%{id: "test", text: "Hello", visual_context: snapshot})
    visual = Enum.find(payload.sections, &(&1.key == :visual_sensory_context))
    assert visual.tag == "fresh"
    assert Enum.any?(visual.items, &(&1.label == "Frame ID" and &1.body == "11"))
    assert Enum.any?(visual.items, &(&1.label == "Used in response reasoning" and &1.body == "No"))
    assert Modal.enrich_saved_payload(payload, %{}).sections == payload.sections
    html = render_component(&Modal.explain_modal/1, open?: true, payload: payload)
    assert html =~ "Visual sensory context"
    assert html =~ "0.543100"
  end

  test "retains historical failure category and bounded rolling summary without raw history" do
    baseline = %{window_limit: 60, sample_count: 4, span_ms: 30_000,
      method: :opencv_v1, newest_analyzed_at_ms: 1_261,
      change: %{count: 3, min: 0.01, max: 0.03, mean: 0.02, stddev: 0.008}}
    status = fixture() |> Map.merge(%{
      failure_count: 1, consecutive_successes: 2,
      last_failure: %{occurred_at_ms: 900, reason: {:snapshot_write, "private/path"}},
      sensory_baseline: baseline
    })
    snapshot = VisualTelemetry.project(status, 2_000)
    assert snapshot.last_error_at_ms == nil
    assert snapshot.last_failure_at_ms == 900
    assert snapshot.last_failure_reason == :snapshot_write
    assert snapshot.consecutive_successes == 2
    assert snapshot.sensory_baseline.change.mean == 0.02
    refute inspect(snapshot) =~ "private/path"
    assert VisualTelemetry.project(status, 800).sensory_baseline == nil
    assert VisualTelemetry.project(status, 800).last_failure_at_ms == nil
    payload = Modal.explain_payload_for(%{id: "rolling", text: "Hello", visual_context: snapshot})
    visual = Enum.find(payload.sections, &(&1.key == :visual_sensory_context))
    assert Enum.any?(visual.items, &(&1.label == "Rolling change mean" and &1.body == "0.020000"))
  end

  test "legacy explanations have an explicit missing history label" do
    payload = Modal.explain_payload_for(%{id: "old", text: "Hello"})
    refute Enum.any?(payload.sections, &(&1.key == :visual_sensory_context))
    html = render_component(&Modal.explain_modal/1, open?: true, payload: payload)
    assert html =~ "No historical visual telemetry was captured for this message."
  end

  test "registered visual region uses its own process and report route" do
    assert Registry.available?(:visual_cortex)
    assert Registry.process_for(:visual_cortex) == Brain.Visual.Cortex
    assert SymbrellaWeb.BrainReport.resolve_region("visual_cortex") == :visual_cortex
  end
end
