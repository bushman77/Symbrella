# apps/symbrella_web/lib/symbrella_web/live/brain_live.ex
defmodule SymbrellaWeb.BrainLive do
  @moduledoc """
  LiveView for the Brain dashboard.
  All page structure is delegated to `SymbrellaWeb.BrainHTML`.
  Mood telemetry + compact HUD are handled by `SymbrellaWeb.BrainLive.MoodHud`.

  • Safe defaults so first render never crashes (even if upstream is quiet)
  • Subscribes to Brain.Bus for blackboard + HUD topics (clock/intent/mood/lifg/wm)
  • Mood telemetry attach/detach delegated to MoodHud
  • Loads inline brain SVG from priv/static/images/brain.svg when available
  • ✅ Periodic, defensive region snapshot + status refresh
  • ✅ Selected-region status panel via `SymbrellaWeb.BrainRuntime`
  • ✅ All-regions status grid (fully registry-driven, no hard-coding)
  • ✅ Region Summary is now registry-driven (RegionRegistry.defn/1 → assigns.region)
  • ✅ Blackboard feed + WM panel (filterable + tolerant of shape drift)
  """

  use SymbrellaWeb, :live_view

  alias SymbrellaWeb.BrainHTML
  alias SymbrellaWeb.Components.Brain.NeuralAtlas
  alias SymbrellaWeb.Components.Brain.AtlasEvidence
  alias SymbrellaWeb.BrainRuntime
  alias SymbrellaWeb.SocialBrainActivity
  alias SymbrellaWeb.CognitiveTraceStore
  alias SymbrellaWeb.Components.Brain.ActivationTrend
  alias SymbrellaWeb.Region.Registry, as: RegionRegistry
  alias SymbrellaWeb.BrainLive.MoodHud
  alias Brain.Bus

  import SymbrellaWeb.BrainLive.MoodHud, only: [mood_hud: 1]

  @blackboard_topic "brain:blackboard"
  @social_topic "brain:social"
  @cognitive_trace_topic "brain:cognitive_trace"
  @hud_topics ~w(brain:clock brain:intent brain:mood brain:lifg brain:wm)
  @refresh_ms 500

  @impl true
  def mount(_params, _session, socket) do
    _ = BrainRuntime.ensure_optional(Brain.Cerebellum)
    _ = BrainRuntime.ensure_optional(Brain.LIFG)

    selected0 = default_selected()

    socket =
      socket
      |> assign_new(:selected, fn -> selected0 end)
      |> assign_new(:regions, fn -> RegionRegistry.keys() end)
      |> assign_new(:region, fn -> region_meta_for(selected0) end)
      |> assign_new(:module_info, fn -> %{} end)
      |> assign_new(:intent, fn -> %{} end)
      |> assign_new(:snapshot, fn -> nil end)
      |> assign_new(:lifg_last, fn -> %{} end)
      |> assign_new(:hippo, fn -> %{window: []} end)
      |> assign_new(:hippo_metrics, fn -> %{} end)
      |> assign_new(:region_state, fn -> %{workspace: [], snapshot: %{}} end)
      |> assign_new(:region_status, fn -> %{} end)
      |> assign_new(:self_portrait, fn -> %{} end)
      |> assign_new(:self_model, fn -> %{} end)
      |> assign_new(:auto, fn -> false end)
      |> assign_new(:clock, fn -> %{} end)
      |> assign_new(:svg_base, fn -> load_brain_svg() end)
      |> assign_new(:brain_view, fn -> :atlas end)
      |> assign_new(:atlas_nodes, fn -> NeuralAtlas.regions() end)
      |> assign_new(:atlas_layer, fn -> :conceptual end)
      |> assign_new(:atlas_display, fn -> :graph end)
      |> assign_new(:atlas_dependencies, fn -> AtlasEvidence.dependencies(NeuralAtlas.regions()) end)
      |> assign_new(:atlas_events, fn -> [] end)
      |> assign_new(:atlas_bus_events, fn -> [] end)
      |> assign_new(:cognitive_traces, fn -> CognitiveTraceStore.latest() end)
      |> assign_new(:atlas_trace_id, fn -> nil end)
      |> assign_new(:bb_filter, fn -> "" end)
      |> assign_new(:wm, fn -> %{} end)
      |> assign_new(:activation_samples, fn -> [] end)
      |> assign_new(:social_activity, fn -> SocialBrainActivity.latest() end)
      |> assign_new(:experiment_error, fn -> nil end)
      |> MoodHud.seed()
      |> maybe_seed_intent_from_brain()
      |> refresh_selected()

    socket =
      if connected?(socket) do
        :ok = Bus.subscribe(@blackboard_topic)
        :ok = Bus.subscribe(@social_topic)
        :ok = Bus.subscribe(@cognitive_trace_topic)
        Enum.each(@hud_topics, &Bus.subscribe/1)
        :timer.send_interval(@refresh_ms, :refresh_selected)

        socket
        |> MoodHud.attach()
        |> seed_blackboard_history()
      else
        socket
      end

    {:ok, socket}
  end

  @impl true
  def terminate(_reason, socket) do
    _ = MoodHud.detach(socket)
    :ok
  end

  @impl true
  def render(assigns) do
    assigns =
      if Map.has_key?(assigns, :mood),
        do: assigns,
        else: Map.put(assigns, :mood, MoodHud.defaults())

    ~H"""
    <Layouts.app flash={@flash} current_scope={assigns[:current_scope]}>
      <div id="brain-report-root">
        <SymbrellaWeb.Components.Brain.ExperimentPanel.panel
          run={assigns[:experiment_run] || %{stage: :idle}} error={assigns[:experiment_error]} />
        {BrainHTML.brain(assigns)}

        <section id="brain-visual-telemetry"
          data-brain-report-section="Visual Sensory Telemetry"
          class="mx-4 my-5 rounded-xl border border-cyan-400/25 bg-zinc-950 p-4 text-zinc-100 sm:mx-6">
          <div class="flex items-center justify-between gap-3">
            <h2 class="text-lg font-semibold text-cyan-200">Visual cortex</h2>
            <button id="select-visual-cortex" type="button" phx-click="select-region"
              phx-value-region="visual_cortex" class="rounded-lg border border-cyan-400/25 px-3 py-2 text-sm">
              Inspect region
            </button>
          </div>
          <p class="mt-1 text-sm text-zinc-400">
            Latest completed sensory sample. Pixel measurements are not neuron activation,
            object recognition or proof of current camera connectivity. Stale samples remain labeled.
          </p>
          <dl class="mt-3 grid grid-cols-1 gap-2 text-sm sm:grid-cols-2">
            <div :for={{label, value} <- SymbrellaWeb.VisualTelemetry.rows(assigns[:visual_telemetry] || %{})}
              class="min-w-0 rounded border border-white/10 p-2">
              <dt class="text-zinc-400">{label}</dt>
              <dd class="break-words font-medium">{value}</dd>
            </div>
          </dl>
        </section>

        <section id="brain-social-activity"
          data-brain-report-section="Social Cognitive Processing"
          class="mx-4 my-5 rounded-xl border border-cyan-400/25 bg-zinc-950 p-4 text-zinc-100 sm:mx-6">
          <h2 class="text-lg font-semibold text-cyan-200">Social cognitive processing</h2>
          <p class="mt-1 text-sm text-zinc-400">
            Colony analysis requests bounded, real Brain.Cell stimulation.
            Stimulus counts do not prove activation reports were received; the live neuron chart
            reflects only observations captured while this page was open. No memory or synaptic learning is performed.
          </p>
          <%= if @social_activity do %>
            <div id="brain-social-metrics" class="mt-3 grid grid-cols-2 gap-3 text-sm sm:grid-cols-3">
              <p>Sentences inspected: <strong>{@social_activity.segments}</strong></p>
              <p>LIFG choices: <strong>{@social_activity.lifg_choices}</strong></p>
              <p>ATL winners: <strong>{@social_activity.atl_winners}</strong></p>
              <p :if={is_map(Map.get(@social_activity, :analyzed_target))}>
                Last analyzed piece:
                <strong>{@social_activity.analyzed_target.label}</strong>
              </p>
              <p>Neuron stimuli issued: <strong>{Map.get(@social_activity, :neuron_stimuli_issued, 0)}</strong></p>
              <p>Observation enabled and stimulated:
                <strong>{get_in(@social_activity, [:neuron_observation_statuses, :stimuli_issued]) || 0} sentences</strong>
              </p>
              <p>Observation disabled:
                <strong>{get_in(@social_activity, [:neuron_observation_statuses, :disabled]) || 0} sentences</strong>
              </p>
              <p>Brain unavailable:
                <strong>{get_in(@social_activity, [:neuron_observation_statuses, :brain_unavailable]) || 0} sentences</strong>
              </p>
              <p>No attested neuron targets:
                <strong>{get_in(@social_activity, [:neuron_observation_statuses, :no_attested_targets]) || 0} sentences</strong>
              </p>
              <p :if={is_integer(Map.get(@social_activity, :runtime_active_neurons_at_completion))}>
                Runtime neurons active at completion (all sources):
                <strong>{@social_activity.runtime_active_neurons_at_completion}</strong>
              </p>
              <p>Supported meanings: <strong>{@social_activity.supported_interpretations}</strong></p>
              <p :if={Map.has_key?(@social_activity, :weak_lifg_choices)}>
                Weak LIFG selections: <strong>{@social_activity.weak_lifg_choices}</strong>
              </p>
              <p :if={Map.has_key?(@social_activity, :low_margin_choices)}>
                Low-margin selections: <strong>{@social_activity.low_margin_choices}</strong>
              </p>
              <p>Sources sampled: <strong>{@social_activity.participants}</strong></p>
              <p>Evidence links: <strong>{@social_activity.relations}</strong></p>
            </div>
            <div :if={is_map(Map.get(@social_activity, :source_breakdown))}
              id="brain-social-source-breakdown"
              class="mt-4 grid gap-3 sm:grid-cols-2">
              <section id="brain-social-original-post"
                class="space-y-1 rounded border border-emerald-400/25 p-3 text-sm">
                <h3 class="font-semibold text-emerald-200">Original post</h3>
                <p>Sentences: <strong>{@social_activity.source_breakdown.original_post.sentences}</strong></p>
                <p>LIFG / ATL: <strong>{@social_activity.source_breakdown.original_post.lifg_choices} /
                  {@social_activity.source_breakdown.original_post.atl_winners}</strong></p>
                <p>Neuron stimuli: <strong>{@social_activity.source_breakdown.original_post.neuron_stimuli}</strong></p>
                <p>Supported sentences: <strong>{@social_activity.source_breakdown.original_post.interpreted_sentences}</strong></p>
              </section>
              <section id="brain-social-replies"
                class="space-y-1 rounded border border-cyan-400/25 p-3 text-sm">
                <h3 class="font-semibold text-cyan-200">Replies</h3>
                <p>Sentences: <strong>{@social_activity.source_breakdown.replies.sentences}</strong></p>
                <p>LIFG / ATL: <strong>{@social_activity.source_breakdown.replies.lifg_choices} /
                  {@social_activity.source_breakdown.replies.atl_winners}</strong></p>
                <p>Neuron stimuli: <strong>{@social_activity.source_breakdown.replies.neuron_stimuli}</strong></p>
                <p>Supported sentences: <strong>{@social_activity.source_breakdown.replies.interpreted_sentences}</strong></p>
                <div :for={reply <- Map.get(@social_activity, :reply_breakdown, [])}
                  class="mt-2 border-t border-white/10 pt-2 text-xs text-zinc-300">
                  <p class="font-medium">Reply {reply.reply_index}</p>
                  <p>{reply.metrics.sentences} sentences · {reply.metrics.neuron_stimuli} stimuli ·
                    {reply.metrics.interpreted_sentences} supported meanings</p>
                </div>
              </section>
            </div>
            <div :if={map_size(Map.get(@social_activity, :structural_reasons, %{})) > 0}
              id="brain-social-structural-reasons" class="mt-3 space-y-1 text-sm">
              <h3 class="font-semibold text-cyan-200">Structural scope observations</h3>
              <p :for={{reason, count} <- Enum.sort(Map.get(@social_activity, :structural_reasons, %{}))}>
                {reason}: <strong>{count}</strong> sentences
              </p>
              <p class="text-xs text-zinc-500">
                Signature coverage only; private structural eligibility gates are not reproduced here.
              </p>
            </div>
            <p class="mt-2 text-xs text-zinc-500">Memory-only aggregate, retained for up to five minutes.</p>
          <% else %>
            <p id="brain-social-idle" class="mt-3 text-sm text-zinc-400">
              No recent Colony analysis. Open a conversation under /social and select Analyze cognition.
            </p>
          <% end %>
        </section>

        <div data-brain-report-section="Selected Region Runtime Configuration">
          <.selected_region_status selected={@selected} status={@region_status} />
        </div>

      </div>

      <!-- Compact Mood HUD overlay (extracted to MoodHud) -->
      <.mood_hud mood={@mood} />
    </Layouts.app>
    """
  end

  # ---------------------------------------------------------------------------
  # Params & UI events
  # ---------------------------------------------------------------------------
  defp fetch_self_model, do: BrainRuntime.self_model_snapshot()

  defp default_selected do
    keys = RegionRegistry.keys()

    cond do
      Enum.member?(keys, :lifg) -> :lifg
      keys != [] -> hd(keys)
      true -> :lifg
    end
  end

  @impl true
  def handle_params(params, _uri, socket) do
    socket =
      case Map.get(params, "r") || Map.get(params, "region") do
        nil ->
          socket

        r when is_binary(r) ->
          sel =
            try do
              String.to_existing_atom(r)
            rescue
              ArgumentError -> socket.assigns.selected
            end

          if RegionRegistry.available?(sel), do: assign(socket, :selected, sel), else: socket
      end

    send(self(), :refresh_selected)
    {:noreply, socket}
  end

  @impl true
  def handle_event("select-region", params, socket) do
    r = Map.get(params, "region") || Map.get(params, "value") || Map.get(params, "r")

    sel =
      cond do
        is_atom(r) ->
          r

        is_binary(r) ->
          try do
            String.to_existing_atom(r)
          rescue
            ArgumentError -> socket.assigns.selected
          end

        true ->
          socket.assigns.selected
      end

    send(self(), :refresh_selected)
    {:noreply, assign(socket, :selected, sel)}
  end

  @impl true
  def handle_event("experiment-start", %{"experiment" => %{"protocol" => id}}, socket) do
    experiment_reply(socket, Brain.Experiment.Runner.start(id))
  end

  def handle_event("experiment-start", _, socket),
    do: experiment_reply(socket, {:error, :unknown_protocol})

  def handle_event("experiment-pause", _, socket),
    do: experiment_reply(socket, Brain.Experiment.Runner.pause())
  def handle_event("experiment-resume", _, socket),
    do: experiment_reply(socket, Brain.Experiment.Runner.resume())
  def handle_event("experiment-abort", _, socket),
    do: experiment_reply(socket, Brain.Experiment.Runner.abort())
  def handle_event("experiment-sync", _, socket),
    do: {:noreply, assign(socket, :experiment_run, experiment_status())}

  # Graph is the primary atlas view; list remains keyboard/touch friendly.
  @impl true
  def handle_event("atlas-display", %{"display" => display}, socket)
      when display in ["graph", "list"] do
    selected = if display == "list", do: :list, else: :graph
    {:noreply, assign(socket, :atlas_display, selected)}
  end

  def handle_event("atlas-display", _params, socket), do: {:noreply, socket}

  # Switch evidence layers without changing Brain execution.
  @impl true
  def handle_event("atlas-layer", %{"layer" => layer}, socket)
      when layer in ["conceptual", "source", "dependencies", "telemetry", "bus", "trace"] do
    selected =
      case layer do
        "dependencies" -> :dependencies
        "source" -> :source
        "telemetry" -> :telemetry
        "bus" -> :bus
        "trace" -> :trace
        _ -> :conceptual
      end

    {:noreply, assign(socket, :atlas_layer, selected)}
  end

  def handle_event("atlas-layer", _params, socket), do: {:noreply, socket}

  # Only switch to a trace that the bounded in-memory observer actually knows.
  @impl true
  def handle_event("atlas-trace", %{"id" => id}, socket) do
    if Enum.any?(socket.assigns.cognitive_traces, &(&1.trace_id == id)) do
      {:noreply, assign(socket, :atlas_trace_id, id)}
    else
      {:noreply, socket}
    end
  end

  def handle_event("atlas-trace", _params, socket), do: {:noreply, socket}

  # Preserve the anatomical diagram and all current live diagnostics.
  @impl true
  def handle_event("brain-view", %{"view" => "atlas"}, socket),
    do: {:noreply, assign(socket, :brain_view, :atlas)}

  def handle_event("brain-view", %{"view" => "anatomy"}, socket),
    do: {:noreply, assign(socket, :brain_view, :anatomy)}

  @impl true
  def handle_event("refresh", _params, socket) do
    send(self(), :refresh_selected)
    {:noreply, socket}
  end

  # Blackboard UI knobs
  @impl true
  def handle_event("bb_filter", %{"q" => q}, socket) when is_binary(q) do
    {:noreply, assign(socket, :bb_filter, q)}
  end

  def handle_event("bb_filter", _params, socket), do: {:noreply, socket}

  @impl true
  def handle_event("bb_clear", _params, socket) do
    {:noreply,
     update(socket, :region_state, fn st ->
       st = st || %{}
       st |> Map.put(:workspace, [])
     end)}
  end

  # ---------------------------------------------------------------------------
  # Incoming telemetry + PubSub
  # ---------------------------------------------------------------------------

  @impl true
  def handle_info(:refresh_selected, socket) do
    {:noreply, refresh_selected(socket)}
  end

  # Mood: delegate to MoodHud
  @impl true
  def handle_info({:mood_event, _, _} = msg, socket), do: MoodHud.on_info(msg, socket)

  @impl true
  def handle_info({:mood_update, _, _} = msg, socket), do: MoodHud.on_info(msg, socket)

  @impl true
  def handle_info({:mood, _} = msg, socket), do: MoodHud.on_info(msg, socket)

  # Blackboard / bus
  @impl true
  def handle_info({:blackboard, env}, socket), do: handle_blackboard(env, socket)

  @impl true
  def handle_info({:brain_bus, env}, socket), do: handle_blackboard(env, socket)

  # Only sanitized stage metadata from the supervised in-memory observer.
  @impl true
  def handle_info({:cognitive_trace_updated, _trace}, socket) do
    {:noreply, assign(socket, :cognitive_traces, CognitiveTraceStore.latest())}
  end

  # A live observation of the isolated external semantic pipeline; do not
  # mutate region snapshots or attribute this to actual neuron activation.
  @impl true
  def handle_info({:social_cognition, activity}, socket) do
    {:noreply, assign(socket, :social_activity, activity)}
  end

  # HUD topics
  @impl true
  def handle_info({:clock, m}, socket), do: {:noreply, assign(socket, :clock, m || %{})}

  @impl true
  def handle_info({:intent, m}, socket) do
    intent = normalize_intent(m, "bus")
    {:noreply, assign(socket, :intent, intent)}
  end

  @impl true
  def handle_info({:lifg_update, m}, socket) do
    lifg_last = m || %{}

    intent_from_lifg =
      lifg_last
      |> extract_intent_any()

    socket =
      socket
      |> assign(:lifg_last, lifg_last)
      |> maybe_assign_intent(intent_from_lifg, "lifg")
      |> maybe_assign_wm(extract_wm_any(lifg_last), "lifg")

    {:noreply, socket}
  end

  @impl true
  def handle_info({:wm, m}, socket) do
    {:noreply, maybe_assign_wm(socket, m, "bus")}
  end

  @impl true
  def handle_info(_msg, socket), do: {:noreply, socket}

  # ---------------------------------------------------------------------------
  # Internal helpers
  # ---------------------------------------------------------------------------

  defp load_brain_svg do
    with {:ok, priv} <- safe_priv_dir(:symbrella_web),
         path <- Path.join([priv, "static", "images", "brain.svg"]),
         true <- File.exists?(path),
         {:ok, svg} <- File.read(path) do
      svg
    else
      _ -> nil
    end
  end

  defp safe_priv_dir(app) do
    try do
      {:ok, :code.priv_dir(app) |> List.to_string()}
    rescue
      _ -> :error
    end
  end

  # ---- Region meta (registry-driven) ----------------------------------------

  defp region_meta_for(region_key) when is_atom(region_key) do
    base =
      try do
        defn = RegionRegistry.defn(region_key)

        case defn do
          %_{} = structure -> Map.from_struct(structure)
          %{} = map -> map
          _ -> %{}
        end
      rescue
        _ -> %{}
      end

    title =
      mget(base, :title) ||
        mget(base, :label) ||
        RegionRegistry.label_for(region_key) ||
        region_key |> Atom.to_string() |> String.upcase()

    %{
      key: region_key,
      title: title,
      subtitle: mget(base, :subtitle) || mget(base, :summary_title),
      desc: mget(base, :desc) || mget(base, :summary) || mget(base, :description),
      modules: listify(mget(base, :modules) || mget(base, :mods) || mget(base, :module)),
      telemetry: listify(mget(base, :telemetry) || mget(base, :telem)),
      config_examples:
        listify(mget(base, :config_examples) || mget(base, :config) || mget(base, :confs))
    }
  end

  defp region_meta_for(_), do: %{}

  defp mget(m, k) when is_map(m), do: Map.get(m, k) || Map.get(m, to_string(k))
  defp mget(_, _), do: nil

  defp listify(nil), do: []
  defp listify(v) when is_list(v), do: v
  defp listify(v), do: [v]

  # ---- Region fetchers ------------------------------------------------------

  defp fetch_snapshot_and_status(region_key),
    do: {BrainRuntime.region_snapshot(region_key), BrainRuntime.region_status(region_key)}

  # ---- SelfPortrait fetch ----------------------------------------------------

  defp fetch_self_portrait, do: BrainRuntime.self_portrait_snapshot() |> normalize_self_portrait()

  defp normalize_self_portrait(%{portrait: %{} = p}), do: normalize_self_portrait(p)
  defp normalize_self_portrait(%{"portrait" => %{} = p}), do: normalize_self_portrait(p)

  defp normalize_self_portrait(%{__struct__: _} = s),
    do: s |> Map.from_struct() |> normalize_self_portrait()

  defp normalize_self_portrait(%{} = p) do
    p
    |> Map.update(:traits, %{}, &(&1 || %{}))
    |> Map.update(:patterns, %{}, &(&1 || %{}))
    |> Map.update(:sources, %{}, &(&1 || %{}))
    |> Map.update(:last_events, [], &(&1 || []))
  end

  defp normalize_self_portrait(other), do: %{value: other}

  # ---------------------------------------------------------------------------
  # Render helpers (panels)
  # ---------------------------------------------------------------------------

  attr :selected, :atom
  attr :status, :map, default: %{}

  defp selected_region_status(assigns) do
    ~H"""
    <div class="mt-6">
      <div class="text-sm font-semibold text-gray-700 dark:text-gray-200 mb-2">
        Selected Region — Status ({@selected})
      </div>

      <div class="rounded-xl border border-gray-200 dark:border-gray-700 p-4 bg-white/75 dark:bg-neutral-900/70">
        <div class="grid grid-cols-1 md:grid-cols-2 gap-4 text-sm">
          <div>
            <div class="font-medium mb-1">Mode & Thresholds</div>
            <div>pMTG mode: {h(status_val(@status, :pmtg_mode))}</div>
            <div>pMTG window_keep: {h(status_val(@status, :pmtg_window_keep))}</div>
            <div>scores: {h(status_val(@status, :scores))}</div>
            <div>margin_threshold: {h(status_val(@status, :margin_threshold))}</div>
            <div>min_margin: {h(status_val(@status, :min_margin))}</div>
            <div>acc_conflict_tau: {h(status_val(@status, :acc_conflict_tau))}</div>
            <div>mwe_fallback: {h(status_val(@status, :mwe_fallback))}</div>
          </div>

          <div>
            <div class="font-medium mb-1">Weights</div>
            <%= case status_val(@status, :weights) do %>
              <% %{} = w -> %>
                <ul class="space-y-0.5">
                  <%= for {k, v} <- w do %>
                    <li>{to_string(k)}: {h(v)}</li>
                  <% end %>
                </ul>
              <% _ -> %>
                <div class="text-gray-500 dark:text-gray-400">—</div>
            <% end %>
          </div>

        </div>
      </div>
    </div>
    """
  end

  defp status_val(m, k) when is_map(m), do: Map.get(m, k) || Map.get(m, to_string(k))
  defp status_val(_, _), do: nil

  defp experiment_status do
    case Brain.Experiment.Runner.status() do
      %{} = run -> run
      _ -> %{stage: :unavailable}
    end
  end

  defp experiment_reply(socket, result) do
    {:noreply, socket
      |> assign(:experiment_error, if(result == :ok, do: nil, else: result))
      |> assign(:experiment_run, experiment_status())}
  end

  defp refresh_selected(socket) do
    selected = socket.assigns[:selected] || default_selected()
    {snapshot, status} = fetch_snapshot_and_status(selected)
    visual = if selected == :visual_cortex, do: snapshot, else: BrainRuntime.visual_snapshot()

    self_portrait = fetch_self_portrait()
    self_model = fetch_self_model()

    snapshot =
      cond do
        is_map(snapshot) -> Map.put(snapshot, :self_portrait, self_portrait)
        true -> %{value: snapshot, self_portrait: self_portrait}
      end

    socket
    |> assign(:snapshot, snapshot)
    |> assign(:visual_telemetry, visual)
    |> assign(:experiment_run, experiment_status())
    |> assign(:clock, BrainRuntime.cycle_snapshot())
    |> assign(:region_status, status)
    |> assign(:self_portrait, self_portrait)
    |> assign(:regions, RegionRegistry.keys())
    |> assign(:region, region_meta_for(selected))
    |> maybe_assign_wm(extract_wm_any(snapshot), "snapshot")
    |> assign(:self_model, self_model)
    |> refresh_wm_from_brain()
    |> sample_neuron_activations()
    |> update(:region_state, fn st ->
      st = st || %{}
      st |> Map.put(:snapshot, snapshot)
    end)
  end

  # Maintain only one minute of observed Brain.Cell activation history in
  # this LiveView. Never poll the 1.7M-row lexicon or synthesize decay here.
  defp sample_neuron_activations(socket) do
    if connected?(socket) do
      case BrainRuntime.activation_snapshot() do
        {:ok, %{} = reports} ->
          update(socket, :activation_samples, fn prior ->
            ActivationTrend.capture(prior, reports, System.system_time(:millisecond))
          end)

        :error ->
          socket
      end
    else
      socket
    end
  end

  defp h(v) when is_tuple(v), do: inspect(v)
  defp h(v) when is_pid(v), do: inspect(v)
  defp h(v) when is_map(v), do: inspect(v)
  defp h(v) when is_list(v) and not is_binary(v), do: inspect(v)
  defp h(v), do: v

  # ---------------------------------------------------------------------------
  # Intent helpers (unchanged)
  # ---------------------------------------------------------------------------

  defp maybe_seed_intent_from_brain(socket) do
    cur = socket.assigns[:intent] || %{}

    if map_size(cur) > 0 do
      socket
    else
      case fetch_global_intent() do
        nil -> socket
        intent -> assign(socket, :intent, stamp_intent(intent, "snapshot"))
      end
    end
  end

  defp fetch_global_intent do
    intent_from_introspect =
      case BrainRuntime.introspection_snapshot() do
        {:ok, snap} -> extract_intent_any(snap)
        :error -> nil
      end

    case intent_from_introspect do
      nil ->
        cond do
          true ->
            case BrainRuntime.brain_snapshot() do
              {:ok, st} -> extract_intent_any(st)
              _ -> nil
            end
        end

      other ->
        other
    end
  end

  defp extract_intent_any(nil), do: nil

  defp extract_intent_any(%{} = m) do
    direct = mget(m, :intent)

    nested =
      mget_in(m, [:core, :intent]) ||
        mget_in(m, [:si, :intent]) ||
        mget_in(m, [:semantic, :intent]) ||
        mget_in(m, [:latest, :intent]) ||
        mget_in(m, [:brain, :intent])

    last =
      mget(m, :last_intent) ||
        mget_in(m, [:brain, :last_intent]) ||
        mget_in(m, [:latest, :last_intent])

    candidate = direct || nested || last

    case normalize_intent(candidate, "state") do
      %{} = i -> i
      _ -> nil
    end
  end

  defp extract_intent_any(v) when is_binary(v), do: normalize_intent(v, "state")
  defp extract_intent_any(_), do: nil

  defp normalize_intent(nil, _src), do: %{}

  defp normalize_intent(v, src) when is_binary(v),
    do: %{label: v, intent: v, source: src, updated_at: now_ms()}

  defp normalize_intent(%{} = m, src) do
    raw_label =
      mget(m, :label) ||
        mget(m, :intent) ||
        mget(m, :name) ||
        mget(m, :type)

    kw = mget(m, :keyword) || mget(m, :key)
    conf = mget(m, :confidence) || mget(m, :score) || mget(m, :prob)
    src0 = mget(m, :source) || src

    label_str =
      case raw_label do
        nil -> nil
        v when is_binary(v) -> v
        v when is_atom(v) -> Atom.to_string(v)
        v -> to_string(v)
      end

    base = %{
      label: label_str,
      intent: Map.get(m, :intent, raw_label),
      keyword: kw,
      confidence: conf,
      source: src0,
      updated_at: now_ms()
    }

    Map.merge(base, m)
  end

  defp normalize_intent(v, src) when is_atom(v),
    do: normalize_intent(Atom.to_string(v), src)

  defp normalize_intent(v, src),
    do: normalize_intent(to_string(v), src)

  defp stamp_intent(%{} = m, src) do
    m
    |> Map.put_new(:source, src)
    |> Map.put(:updated_at, now_ms())
  end

  defp mget_in(m, [k | rest]) when is_map(m) do
    case mget(m, k) do
      %{} = next -> mget_in(next, rest)
      other -> other
    end
  end

  defp mget_in(_, _), do: nil

  defp now_ms, do: System.system_time(:millisecond)

  # ---------------------------------------------------------------------------
  # WM helpers
  # ---------------------------------------------------------------------------

  defp extract_wm_any(nil), do: nil

  defp extract_wm_any(%{} = m) do
    direct = mget(m, :wm) || mget(m, :working_memory)

    nested =
      mget_in(m, [:core, :wm]) ||
        mget_in(m, [:brain, :wm]) ||
        mget_in(m, [:latest, :wm]) ||
        mget_in(m, [:state, :wm]) ||
        mget_in(m, [:regions, :wm])

    cand = direct || nested

    case cand do
      nil -> nil
      %{} = mm -> mm
      other -> %{value: other}
    end
  end

  defp extract_wm_any(other), do: %{value: other}

  defp maybe_assign_wm(socket, wm, src) do
    case wm do
      nil ->
        socket

      %{} = m ->
        # If someone passed a Brain.snapshot_wm-like map, normalize it
        if is_list(mget(m, :wm)) do
          assign(socket, :wm, normalize_wm_snapshot(m, src))
        else
          assign(socket, :wm, Map.merge(%{source: src, updated_at: now_ms()}, m))
        end

      other ->
        assign(socket, :wm, %{source: src, updated_at: now_ms(), value: other})
    end
  end

  defp maybe_assign_intent(socket, nil, _src), do: socket

  defp maybe_assign_intent(socket, %{} = intent, src),
    do: assign(socket, :intent, stamp_intent(intent, src))

  # ---------------------------------------------------------------------------
  # Blackboard handler (now wraps events with timestamp + tag)
  # ---------------------------------------------------------------------------

  defp handle_blackboard(env, socket) do
    socket =
      socket
      |> maybe_assign_intent(extract_intent_any(env), "blackboard")
      |> maybe_assign_wm(extract_wm_any(env), "blackboard")
      |> maybe_refresh_wm_on_wm_update(env)

    bb_event = wrap_bb_event(env)

    socket =
      socket
      |> update(:atlas_events, fn events ->
        AtlasEvidence.capture(events, env, socket.assigns.atlas_nodes)
      end)
      |> update(:atlas_bus_events, fn events ->
        AtlasEvidence.capture_bus(events, env, socket.assigns.atlas_nodes)
      end)

    {:noreply,
     update(socket, :region_state, fn st ->
       st = st || %{}
       ws = upsert_blackboard_event(bb_event, st[:workspace] || [], 100)
       Map.put(st, :workspace, ws)
     end)}
  end

  defp wrap_bb_event(env) do
    %{
      id: :erlang.unique_integer([:positive, :monotonic]),
      at_ms: mget(env, :at_ms) || now_ms(),
      tag: bb_tag(env),
      env: env
    }
  end

  defp seed_blackboard_history(socket) do
    history = BrainRuntime.blackboard_history(50)

    events =
      history
      |> Enum.reverse()
      |> Enum.reduce([], fn env, acc ->
        env
        |> wrap_bb_event()
        |> upsert_blackboard_event(acc, 100)
      end)

    update(socket, :region_state, fn st ->
      st = st || %{}
      Map.put(st, :workspace, events)
    end)
  end

  defp upsert_blackboard_event(%{env: %{} = env} = event, events, keep) when is_list(events) do
    case {mget(env, :kind), mget(env, :turn_id)} do
      {:ml_turn, turn_id} when not is_nil(turn_id) ->
        rest =
          Enum.reject(events, fn
            %{env: %{} = other} ->
              mget(other, :kind) == :ml_turn and mget(other, :turn_id) == turn_id

            _ ->
              false
          end)

        [event | rest] |> Enum.take(keep)

      _ ->
        [event | events] |> Enum.take(keep)
    end
  end

  defp upsert_blackboard_event(event, events, keep),
    do: [event | List.wrap(events)] |> Enum.take(keep)

  defp bb_tag(%{} = env) do
    if mget(env, :kind) == :telemetry and is_list(mget(env, :event)) do
      Enum.map_join(mget(env, :event), "/", &to_string/1)
    else
      bb_tag_payload(env)
    end
  end

  defp bb_tag(_), do: :event

  defp bb_tag_payload(%{} = env) do
    cond do
      is_atom(mget(env, :region)) -> mget(env, :region)
      is_binary(mget(env, :region)) -> mget(env, :region)
      is_atom(mget(env, :tag)) -> mget(env, :tag)
      is_binary(mget(env, :tag)) -> mget(env, :tag)
      not is_nil(mget(env, :lifg)) -> :lifg
      not is_nil(mget(env, :pmtg)) -> :pmtg
      not is_nil(mget(env, :hippocampus)) -> :hippocampus
      not is_nil(mget(env, :mood)) -> :mood
      not is_nil(mget(env, :wm)) or not is_nil(mget(env, :working_memory)) -> :wm
      not is_nil(mget(env, :intent)) -> :intent
      true -> :event
    end
  end

  defp maybe_refresh_wm_on_wm_update(socket, %{} = env) do
    kind = mget(env, :kind)
    event = mget(env, :event)

    if kind == :telemetry and event == [:brain, :wm, :update] do
      refresh_wm_from_brain(socket)
    else
      socket
    end
  end

  defp refresh_wm_from_brain(socket) do
    case fetch_wm_snapshot() do
      {:ok, %{} = wm} -> assign(socket, :wm, wm)
      _ -> socket
    end
  end

  defp fetch_wm_snapshot do
    case BrainRuntime.wm_snapshot() do
      {:ok, %{} = snap} -> {:ok, normalize_wm_snapshot(snap, "brain")}
      other -> other
    end
  end

  defp normalize_wm_snapshot(%{} = snap, src) do
    items = List.wrap(mget(snap, :wm) || [])
    cfg = mget(snap, :cfg) || %{}
    cap = mget(cfg, :capacity)

    %{
      source: src,
      updated_at: now_ms(),
      size: length(items),
      capacity: cap,
      items: items,
      attention: mget(snap, :attention) || %{},
      cfg: cfg
    }
  end
end
