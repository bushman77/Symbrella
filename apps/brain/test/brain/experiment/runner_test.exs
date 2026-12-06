defmodule Brain.Experiment.RunnerTest do
  use ExUnit.Case, async: false
  alias Brain.Experiment.{Protocol, Report, Runner}

  test "fixed protocol has preparation and measurement intervals" do
    assert {:ok, protocol} = Protocol.fetch("visual_stimulus_response")
    assert Enum.map(protocol.phases, & &1.id) == [:baseline, :occlusion, :restoration, :left, :right]
    assert Enum.all?(protocol.phases, &(&1.preparation_ms == 10_000 and &1.duration_ms == 30_000))
    assert {:error, :unknown_protocol} = Protocol.fetch("arbitrary")
  end

  test "half-open observation windows exclude preparation and pause gaps" do
    windows = [%{phase: :baseline, start_ms: 100, end_ms: 200},
      %{phase: :baseline, start_ms: 300, end_ms: 400},
      %{phase: :occlusion, start_ms: 500, end_ms: nil}]
    assert Report.phase_for(windows, 99) == nil
    assert Report.phase_for(windows, 100) == :baseline
    assert Report.phase_for(windows, 200) == nil
    assert Report.phase_for(windows, 299) == nil
    assert Report.phase_for(windows, 350) == :baseline
    assert Report.phase_for(windows, 500) == :occlusion
  end

  test "projection is numerical and statistics do not mix methods or nil comparisons" do
    f = %{kind: :visual_features, source: :camera, observed_at_ms: 100,
      analyzed_at_ms: 200, frame_id: 1, method: :opencv_v1, mean_luminance: 0.5,
      frame_path: "private.jpg", image: <<1, 2, 3>>, change_fraction: nil,
      sensory_metrics: %{mean_rgb: %{red: 0.7}, hue_histogram: List.duplicate(0.02, 12)}}
    row = Report.project(f)
    refute Map.has_key?(row, :frame_path)
    refute Map.has_key?(row, :image)
    assert row.mean_red == 0.7
    assert row.hue_0 == 0.02
    assert row.hue_11 == 0.02
    rows = [Map.put(row, :phase, :baseline),
      %{Map.put(row, :phase, :baseline) | luminance: 0.7, change_fraction: 0.2},
      %{Map.put(row, :phase, :baseline) | method: :grayscale_8x8, luminance: 1.0}]
    [summary | _] = Report.summaries(Protocol.visual().phases, rows)
    assert summary.count == 3
    opencv = Enum.find(summary.methods, &(&1.method == :opencv_v1))
    assert_in_delta opencv.metrics.luminance.mean, 0.6, 1.0e-10
    assert opencv.metrics.change_fraction.count == 1
  end

  test "server clock transitions, pause, resume, attribution and completion without LiveView" do
    {:ok, pid} = start_supervised({Runner, name: nil})
    assert Runner.status(pid).stage == :idle
    assert :ok = Runner.start("visual_stimulus_response", pid)
    assert Runner.status(pid).stage == :preparing
    assert {:error, :already_running} = Runner.start("visual_stimulus_response", pid)
    token = :sys.get_state(pid).token
    send(pid, {:advance, token})
    run = Runner.status(pid)
    assert run.stage == :measuring
    [window] = run.windows
    row = %{frame_id: 10, method: :opencv_v1, observed_at_ms: window.start_ms,
      analyzed_at_ms: window.start_ms, luminance: 0.5}
    send(pid, {:experiment_sample, row})
    send(pid, {:experiment_sample, row})
    assert length(Runner.status(pid).samples) == 1
    assert :ok = Runner.pause(pid)
    assert Runner.status(pid).stage == :paused
    assert :ok = Runner.resume(pid)
    assert Runner.status(pid).stage == :measuring
    assert length(Runner.status(pid).windows) == 2
    for _ <- 1..9 do
      send(pid, {:advance, :sys.get_state(pid).token})
      Runner.status(pid)
    end
    assert Runner.status(pid).stage == :completed
    assert :ok = Runner.start("visual_stimulus_response", pid)
    assert :ok = Runner.abort(pid)
    assert Runner.status(pid).stage == :aborted
    assert Runner.status(pid).samples == []
  end
end
