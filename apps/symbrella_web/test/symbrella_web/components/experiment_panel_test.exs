defmodule SymbrellaWeb.ExperimentPanelTest do
  use SymbrellaWeb.ConnCase, async: true
  import Phoenix.LiveViewTest
  alias SymbrellaWeb.Components.Brain.ExperimentPanel
  alias Brain.Experiment.Protocol

  test "idle laboratory exposes fixed experiment selector" do
    html = render_component(&ExperimentPanel.panel/1, run: %{stage: :idle})
    assert html =~ "Sensory laboratory"
    assert html =~ "visual_stimulus_response"
    assert html =~ "Start experiment"
  end

  test "active phase displays instruction, countdown and controls" do
    protocol = Protocol.visual()
    run = %{id: 1, protocol: protocol, index: 1, phase: Enum.at(protocol.phases, 1),
      stage: :measuring, remaining_ms: 24_000, samples: [], overflow: 0, summaries: []}
    html = render_component(&ExperimentPanel.panel/1, run: run)
    assert html =~ "Cover the camera"
    assert html =~ "24s"
    assert html =~ "experiment-pause"
    assert html =~ "experiment-abort"
    assert html =~ "experiment-download"
  end
end
