defmodule SymbrellaWeb.BrainReportCopyTest do
  use SymbrellaWeb.ConnCase, async: true

  import Phoenix.LiveViewTest

  alias SymbrellaWeb.BrainHTML
  alias SymbrellaWeb.Components.Brain.Panels

  defmodule TestRuntime do
    def blackboard_history(100), do: [%{kind: :telemetry, evidence: "FULL_UNFILTERED_PAYLOAD"}]
    def cycle_snapshot, do: %{seq: 12}
    def mood_snapshot, do: %{exploration: 0.6}
    def brain_snapshot, do: {:ok, %{active: true}}
    def self_model_snapshot, do: %{uncertainty: 0.2}
    def self_portrait_snapshot, do: %{source: :test}
    def wm_snapshot, do: {:ok, %{wm: ["active memory"]}}
    def region_snapshot(:hippocampus) do
      # Match Brain.Introspect.region_state/1, used by BrainRuntime.
      %{ok?: true, status: %{region: :hippocampus, state: %{last_relevance_shadow: %{
        mode: :live_relevance_first, status: :compared, live_influence: :applied_to_memory_ranking,
        candidates: [%{legacy_score: 0.01, proposed_score: 0.8}]
      }}}}
    end
    def region_snapshot(_), do: %{lifg: :active}
    def region_status(_), do: %{status: :up}
    def all_region_status, do: %{lifg: %{status: :up}}
  end

  test "brain dashboard preserves cognitive sections while excluding redundant process cards" do
    html =
      render_component(&Panels.brain/1,
        selected: :lifg,
        regions: [:lifg],
        snapshot: %{},
        region_state: %{workspace: []},
        region_status: %{},
        mood: %{levels: %{}, derived: %{}, tone: :neutral},
        wm: %{size: 0, capacity: 12, items: []},
        clock: %{},
        intent: %{}
      )

    assert html =~ ~s(id="brain-report-copy-btn")
    refute html =~ ~s(phx-hook="BrainReportCopy")
    assert html =~ ~s(id="brain-report-view-btn")
    assert html =~ "Copy Full Brain Report"
    assert html =~ "Open Report Text"
    assert html =~ "Download .txt"
    assert html =~ ~s(id="brain-report-download-btn")
    assert html =~ "/brain/report.txt?region=lifg"
    assert html =~ ~s(data-brain-report-section="HUD, Clock, Intent, Mood and Self-Model")
    assert html =~ ~s(data-brain-report-section="Selected Region Summary and Snapshot")
    assert html =~ ~s(data-brain-report-section="Complete Blackboard Feed")
    assert html =~ ~s(data-brain-report-section="Read-only Colony Cognition")
    assert html =~ ~s(data-brain-report-section="Working Memory")
    refute html =~ ~s(data-brain-report-section="Live Region State")
    refute html =~ ~s(data-brain-report-section="Module Status")
    assert html =~ ~s(data-brain-report-section="Current Mood and Neuromodulators")
  end

  test "Neural Atlas keeps region inspection and working memory without process cards" do
    html =
      render_component(&Panels.brain/1,
        brain_view: :atlas,
        selected: :prefrontal,
        regions: [:prefrontal, :lifg],
        snapshot: %{},
        region_state: %{workspace: []},
        region_status: %{status: :available},
        mood: %{levels: %{}, derived: %{}, tone: :neutral},
        wm: %{size: 0, capacity: 12, items: []},
        clock: %{},
        intent: %{},
        atlas_nodes: SymbrellaWeb.Components.Brain.NeuralAtlas.regions()
      )

    assert html =~ ~s(id="brain-neural-atlas")
    assert html =~ ~s(id="atlas-inspector")
    assert html =~ ~s(data-brain-report-section="Selected Region Summary and Snapshot")
    assert html =~ ~s(data-brain-report-section="Working Memory")
    assert html =~ ~s(data-brain-report-section="Current Mood and Neuromodulators")
    refute html =~ ~s(data-brain-report-section="Live Region State")
    refute html =~ ~s(data-brain-report-section="Module Status")
    refute html =~ "All Regions — Live Status"
  end

  test "both brain views expose the same standalone region clipboard target" do
    for mode <- [:anatomy, :atlas] do
      html =
        render_component(&Panels.brain/1,
          brain_view: mode,
          selected: :hippocampus,
          regions: [:hippocampus],
          snapshot: %{},
          region_state: %{workspace: []},
          region_status: %{},
          mood: %{levels: %{}, derived: %{}, tone: :neutral},
          wm: %{size: 0, capacity: 12, items: []},
          clock: %{},
          intent: %{},
          atlas_nodes: SymbrellaWeb.Components.Brain.NeuralAtlas.regions()
        )

      assert html =~ ~s(id="region-copy-button-hippocampus")
      assert html =~ ~s(id="region-summary-copy-hippocampus")
      assert html =~ ~s(data-clipboard-target="#region-summary-copy-hippocampus")
      assert html =~ ~s(data-brain-report-source="#region-summary-copy-hippocampus")
      refute html =~ ~s(phx-hook="ClipboardCopy")
      refute html =~ "navigator.clipboard"
    end
  end

  test "Blackboard and working memory use standalone clipboard controls" do
    blackboard = render_component(&BrainHTML.blackboard_panel/1, events: [], filter: "")
    wm = render_component(&BrainHTML.wm_panel/1, wm: %{items: [%{payload: %{kind: :test}}]})

    assert blackboard =~ ~s(data-clipboard-target="#blackboard-copy-target")
    assert wm =~ ~s(data-clipboard-target="#wm-copy-target")
    refute blackboard =~ ~s(phx-hook="ClipboardCopy")
    refute wm =~ ~s(phx-hook="ClipboardCopy")
  end

  test "BrainLive keeps selected configuration without the all-region PID dashboard" do
    html =
      render_component(&SymbrellaWeb.BrainLive.render/1,
        flash: %{},
        current_scope: nil,
        selected: :lifg,
        regions: [:lifg],
        brain_view: :atlas,
        atlas_nodes: SymbrellaWeb.Components.Brain.NeuralAtlas.regions(),
        snapshot: %{},
        region_state: %{workspace: []},
        region_status: %{
          status: :up,
          pid: self(),
          queue: 0,
          margin_threshold: 0.15,
          weights: %{lex_fit: 0.2}
        },
        social_activity: nil,
        mood: %{levels: %{}, derived: %{}, tone: :neutral},
        wm: %{size: 0, capacity: 12, items: []},
        clock: %{},
        intent: %{}
      )

    assert html =~ ~s(data-brain-report-section="Selected Region Runtime Configuration")
    assert html =~ "margin_threshold"
    assert html =~ "lex_fit"
    assert html =~ ~s(id="brain-neural-atlas")
    refute html =~ ~s(data-brain-report-section="All Regions Live Status")
    refute html =~ "All Regions — Live Status"
    refute html =~ "Module Status —"
    refute html =~ "Process</div>"
  end

  test "full blackboard export contains events hidden by an active filter" do
    now = System.system_time(:millisecond)

    events = [
      %{tag: :core_response, at_ms: now, env: %{kind: :telemetry, marker: "VISIBLE_REPORT_ITEM"}},
      %{tag: :lifg_score, at_ms: now, env: %{kind: :telemetry, marker: "HIDDEN_FROM_FILTER_BUT_INCLUDED"}}
    ]

    html = render_component(&BrainHTML.blackboard_panel/1,
      events: events,
      filter: "core_response",
      limit: 50
    )

    assert html =~ "showing 1 / 2"
    assert html =~ ~s(id="blackboard-copy-target")
    assert html =~ ~s(id="blackboard-full-copy-target")
    assert html =~ "HIDDEN_FROM_FILTER_BUT_INCLUDED"
  end

  test "unfiltered blackboard export reuses existing full copy target" do
    html = render_component(&BrainHTML.blackboard_panel/1, events: [], filter: "")

    assert html =~ ~s(id="blackboard-copy-target")
    refute html =~ ~s(id="blackboard-full-copy-target")
  end

  test "standalone Brain report handler is served without an asset compilation" do
    priv_dir = :symbrella_web |> :code.priv_dir() |> to_string()
    script = Path.join(priv_dir, "static/assets/brain_report_copy.js")

    assert File.exists?(script)
    source = File.read!(script)
    assert source =~ "brain-report-copy-btn"
    assert source =~ "brain-report-view-btn"
    assert source =~ "Complete Brain"
    assert source =~ "downloadReport"
  end

  test "native plain-text Brain report route is usable without JavaScript", %{conn: conn} do
    conn = get(conn, "/brain/report.txt?region=lifg")

    assert response(conn, 200) =~ "Symbrella - Complete Brain Diagnostics"
    assert response(conn, 200) =~ "Selected region: lifg"
    assert response(conn, 200) =~ "Blackboard history"
    assert get_resp_header(conn, "content-type") == ["text/plain; charset=utf-8"]
    assert get_resp_header(conn, "content-disposition") == ["inline"]
  end

  test "native Brain report downloads a text attachment", %{conn: conn} do
    conn = get(conn, "/brain/report.txt?region=lifg&download=1")

    assert response(conn, 200) =~ "Complete Brain Diagnostics"
    assert [disposition] = get_resp_header(conn, "content-disposition")
    assert disposition =~ "attachment;"
    assert disposition =~ "symbrella-brain-lifg-"
    assert disposition =~ ".txt"
  end

  defmodule AttentiveRuntime do
    defdelegate blackboard_history(limit), to: SymbrellaWeb.BrainReportCopyTest.TestRuntime
    defdelegate cycle_snapshot(), to: SymbrellaWeb.BrainReportCopyTest.TestRuntime
    defdelegate mood_snapshot(), to: SymbrellaWeb.BrainReportCopyTest.TestRuntime
    defdelegate brain_snapshot(), to: SymbrellaWeb.BrainReportCopyTest.TestRuntime
    defdelegate self_model_snapshot(), to: SymbrellaWeb.BrainReportCopyTest.TestRuntime
    defdelegate self_portrait_snapshot(), to: SymbrellaWeb.BrainReportCopyTest.TestRuntime
    defdelegate region_snapshot(region), to: SymbrellaWeb.BrainReportCopyTest.TestRuntime
    defdelegate region_status(region), to: SymbrellaWeb.BrainReportCopyTest.TestRuntime
    defdelegate all_region_status(), to: SymbrellaWeb.BrainReportCopyTest.TestRuntime

    def wm_snapshot do
      {:ok, %{wm: [%{
        payload: %{
          kind: :comprehension_frame,
          context: %{
            topic: "Russia-Ukraine war",
            focus_transition: :sustain,
            verification: :conversation_context_only,
            attention: %{scope: :session, salience: 1.0}
          }
        }
      }]}}
    end
  end

  test "server-side Brain report exposes the same attention as the WM panel" do
    report = SymbrellaWeb.BrainReport.generate(:lifg, runtime: AttentiveRuntime)
    assert report =~ "===== Conversational attention ====="
    assert report =~ "Russia-Ukraine war"
    assert report =~ "salience: 1.0"
    assert report =~ "wm_admission: :admitted"
    assert report =~ "conversation_context_only"
  end

  test "native hippocampus report includes the captured ranking comparison" do
    report = SymbrellaWeb.BrainReport.generate(:hippocampus, runtime: TestRuntime)

    assert [_, section] = String.split(report, "===== Hippocampal relevance ranking (active vs legacy) =====\n", parts: 2)
    comparison = section |> String.split("\n\n=====", parts: 2) |> hd()
    assert comparison =~ "live_influence: :applied_to_memory_ranking"
    assert comparison =~ "legacy_score: 0.01"
    assert comparison =~ "proposed_score: 0.8"
  end

  test "native exporter reads the source blackboard data, not the visible HTML filter" do
    text = SymbrellaWeb.BrainReport.generate(:lifg,
      runtime: TestRuntime,
      captured_at: ~U[2026-10-13 12:00:00Z]
    )

    assert text =~ "Captured UTC: 2026-10-13T12:00:00Z"
    assert text =~ "FULL_UNFILTERED_PAYLOAD"
    assert text =~ "active memory"
    assert text =~ "===== Conversational attention ====="
    assert text =~ "===== All region process statuses ====="
    assert text =~ "===== Read-only Colony cognition (not neuron activation) ====="
  end

end
