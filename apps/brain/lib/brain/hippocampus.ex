# apps/brain/lib/brain/hippocampus.ex
defmodule Brain.Hippocampus do
  @moduledoc """
  Hippocampus — in-memory episodic window with lightweight recall + DB persistence.

  Window shape:
    window :: [{ts_ms, episode}]
    episode :: %{slate: map(), meta: map(), norms: MapSet.t()}

  Key behavior:
    • encode/2 appends an episode into the rolling window and persists (best-effort)
    • recall/2 ranks memory (and optionally DB/hybrid via Brain.Hippocampus.DB)
    • attach_episodes/2 writes recall results into si.evidence[:episodes]

  Important:
    • Warm start rehydrates the in-memory window from Db.Episode.recent/1
    • Opts merging is tolerant: map or keyword are accepted; normalized to map
  """

  use GenServer
  require Logger

  alias Brain.Hippocampus.{Window, Recall, Normalize, Evidence, Config, Telemetry, DB, Writer, TurnTrace}

  @type slate :: map()
  @type meta :: map()
  @type episode :: %{
          required(:slate) => slate(),
          required(:meta) => meta(),
          required(:norms) => MapSet.t()
        }
  @type window :: [{non_neg_integer(), episode()}]

  @typedoc """
  Ranked recall result.

  * `:score` is the backend-specific relevance score.
  * `:at` is the episode timestamp in milliseconds.
  * `:episode` contains the remembered `%{slate, meta, norms}` payload.
  """
  @type recall_result :: %{
          required(:score) => float(),
          required(:at) => non_neg_integer(),
          required(:episode) => episode()
        }

  @boot_warm_limit 200

  # ────────────────────────────────────────────────────────────────────────────
  # Public API
  # ────────────────────────────────────────────────────────────────────────────

  def start_link(opts \\ []),
    do: GenServer.start_link(__MODULE__, %{}, Keyword.merge([name: __MODULE__], opts))

  @spec encode(map(), map()) :: map()
  def encode(%{} = slate, meta \\ %{}) when is_map(meta) do
    if TurnTrace.active?() do
      {:ok, episode, at_ms} = GenServer.call(__MODULE__, {:encode, slate, meta, :trace})
      TurnTrace.encode(episode, at_ms)
    else
      :ok = GenServer.call(__MODULE__, {:encode, slate, meta})
    end

    slate
  end

  @doc """
  Write an explicit fact only if PostgreSQL confirms the insert. The ordinary
  encode/2 path remains best-effort for non-critical episodic observations.
  """
  @spec encode_verified_fact(map(), map()) :: :ok | {:error, atom()}
  def encode_verified_fact(%{} = slate, %{kind: :fact} = meta) do
    case GenServer.call(__MODULE__, {:encode_verified_fact, slate, meta}) do
      {:ok, episode, at_ms} ->
        if TurnTrace.active?(), do: TurnTrace.encode(episode, at_ms)
        :ok

      {:error, _} = error ->
        error
    end
  end

  def encode_verified_fact(_, _), do: {:error, :invalid_fact}

  @doc """
  Persist explicitly user-reported spatial observations in Hippocampus.

  These are autobiographical *reports*, not externally verified facts. A
  successful result means PostgreSQL accepted the episode. Recall is scoped
  by a stable owner key rather than the transient chat session.
  """
  @spec encode_user_observation(map(), map()) :: :ok | {:error, atom()}
  def encode_user_observation(%{} = slate, %{kind: kind} = meta)
      when kind in [:user_reported_spatial, :user_reported_event] do
    case GenServer.call(__MODULE__, {:encode_user_observation, slate, meta}) do
      {:ok, episode, at_ms} ->
        if TurnTrace.active?(), do: TurnTrace.encode(episode, at_ms)
        :ok

      {:error, _} = error ->
        error
    end
  end

  def encode_user_observation(_, _), do: {:error, :invalid_observation}

  @doc """
  Generic, typed user-reported event write. The event must already be
  normalized and attributed by its caller. PostgreSQL confirmation is
  required before an episode enters the in-memory window.
  """
  @spec encode_user_event(map(), map()) :: :ok | {:error, atom()}
  def encode_user_event(%{} = slate, %{kind: :user_reported_event} = meta),
    do: encode_user_observation(slate, meta)

  def encode_user_event(_, _), do: {:error, :invalid_event}

  @doc "Find the newest owner-scoped event for an exact entity and relation."
  @spec user_event(String.t(), String.t(), String.t()) :: map() | nil
  def user_event(owner, entity_key, relation)
      when is_binary(owner) and is_binary(entity_key) and is_binary(relation) do
    GenServer.call(__MODULE__, {:user_event, owner, entity_key, relation})
  end

  def user_event(_, _, _), do: nil

  @doc "Reverse role lookup for one exact spatial predicate and location."
  @spec spatial_actor(String.t(), String.t(), String.t(), String.t()) :: map() | nil
  def spatial_actor(owner, predicate, position, location)
      when is_binary(owner) and is_binary(predicate) and
           is_binary(position) and is_binary(location) do
    GenServer.call(__MODULE__, {:spatial_actor, owner, predicate, position, location})
  end

  def spatial_actor(_, _, _, _), do: nil

  @doc "Reverse current-action lookup for exactly one actor matching an attested verb surface and patient."
  @spec action_actor(String.t(), String.t(), String.t()) :: map() | nil
  def action_actor(owner, surface_predicate, patient)
      when is_binary(owner) and is_binary(surface_predicate) and is_binary(patient) do
    GenServer.call(__MODULE__, {:action_actor, owner, surface_predicate, patient})
  end

  def action_actor(_, _, _), do: nil

  @doc "Return exactly one current action event for an actor; ambiguous actions return nil."
  @spec unique_action(String.t(), String.t()) :: map() | nil
  def unique_action(owner, entity_key) when is_binary(owner) and is_binary(entity_key) do
    GenServer.call(__MODULE__, {:unique_action, owner, entity_key})
  end

  def unique_action(_, _), do: nil

  @doc "Chronological evidence for one entity, newest first, independently of chat session."
  @spec user_event_history(String.t(), String.t(), pos_integer()) :: [map()]
  def user_event_history(owner, entity_key, limit \\ 8)

  def user_event_history(owner, entity_key, limit)
      when is_binary(owner) and is_binary(entity_key) and is_integer(limit) and limit > 0 do
    GenServer.call(__MODULE__, {:user_event_history, owner, entity_key, min(limit, 30)})
  end

  def user_event_history(_, _, _), do: []

  @doc "Retrieve the latest persisted user-reported placement for one owner and object."
  @spec user_observation(String.t(), String.t()) :: map() | nil
  def user_observation(owner, key)
      when is_binary(owner) and is_binary(key) and byte_size(owner) > 0 and byte_size(key) > 0 do
    GenServer.call(__MODULE__, {:user_observation, owner, key})
  end

  def user_observation(_, _), do: nil

  @doc "Retrieve bounded, newest-first spatial reports for one trusted owner."
  def user_observation_history(owner, key, limit)
      when is_binary(owner) and is_binary(key) and is_integer(limit) and limit > 0 do
    GenServer.call(__MODULE__, {:user_observation_history, owner, key, min(limit, 30)})
  end

  def user_observation_history(_, _, _), do: []

  @doc """
  Write an explicitly self-tagged autobiographical episode.

  This is the Hippocampus-facing boundary for Brain-owned self memory. Callers
  provide a small `kind` and JSON-safe `payload`; Hippocampus supplies stable
  self/autobiographical tags so later recall can filter these episodes without
  inferring selfhood from free text.
  """
  @spec write_self_memory(atom() | String.t(), map(), map()) :: map()
  def write_self_memory(kind, payload, meta \\ %{}) when is_map(payload) and is_map(meta) do
    kind_s = normalize_self_kind(kind)

    slate = %{
      winners: self_memory_winners(kind_s, payload),
      tags: ["self", "self_memory", "autobiographical", kind_s],
      payload: payload
    }

    meta =
      meta
      |> Map.put(:kind, kind_s)
      |> Map.put(:subject, :symbrella)
      |> Map.put(:self?, true)
      |> Map.put(:autobiographical?, true)
      |> Map.update(:tags, slate.tags, fn tags ->
        (List.wrap(tags) ++ slate.tags)
        |> Enum.map(&to_string/1)
        |> Enum.uniq()
      end)
      |> Map.put(:payload, payload)

    encode(slate, meta)
  end

  @spec fact(atom() | String.t()) :: term() | nil
  def fact(key) when is_atom(key) or is_binary(key) do
    value = GenServer.call(__MODULE__, {:fact, key})
    TurnTrace.fact(key, value)
    value
  end

  @doc """
  Recall ranked episodes for cues from the configured source.

  Sources:

    * `:memory` - in-memory symbolic window scored by Jaccard overlap and recency.
    * `:db` - pgvector-backed DB recall via `Db.Episode`; requires `:embedding`.
    * `:hybrid` - memory recall plus DB recall when `:embedding` is supplied.

  Returns a list of `%{score, at, episode}` maps.
  """
  @spec recall(list() | map(), keyword()) :: [recall_result()]
  def recall(cues, opts \\ []) when is_list(cues) or is_map(cues) do
    options = normalize_opts(opts)
    results = GenServer.call(__MODULE__, {:recall, cues, options})
    TurnTrace.recall(:recall, cues, options, results)
    results
  end

  @doc """
  Recall only explicitly self-tagged autobiographical episodes.

  This filter does not infer selfhood from free text. An episode must carry the
  write-side self-memory contract, either through metadata booleans or stable
  self/autobiographical tags.
  """
  @spec recall_self_memories(list() | map(), keyword()) :: [recall_result()]
  def recall_self_memories(cues, opts \\ []) when is_list(cues) or is_map(cues) do
    options = normalize_opts(opts)
    results = GenServer.call(__MODULE__, {:recall_self, cues, options})
    TurnTrace.recall(:recall_self, cues, options, results)
    results
  end

  @doc """
  Recall episodes and attach them under `si.evidence[:episodes]`.

  Attached episodes keep the same `%{score, at, episode}` recall result shape, with
  `episode.slate.winners` normalized for downstream inspection when possible.
  """
  @spec attach_episodes(map(), keyword()) :: map()
  def attach_episodes(si, opts \\ []) when is_map(si) or is_struct(si) do
    options = normalize_opts(opts)
    cues = attachment_cues(si, options)
    options = Map.put(options, :cues, cues)

    attached = GenServer.call(__MODULE__, {:attach, si, options})
    evidence = Map.get(attached, :evidence) || %{}
    results = Map.get(evidence, :episodes) || []

    # Trace the exact cues used for retrieval, not the whole SemanticInput.
    TurnTrace.recall(:attach, cues, options, results)
    attached
  end

  @spec configure(keyword()) :: :ok
  def configure(opts) when is_list(opts),
    do: GenServer.call(__MODULE__, {:configure, normalize_opts(opts)})

  @spec reset() :: :ok
  def reset, do: GenServer.call(__MODULE__, :reset)

  @spec snapshot() :: map()
  def snapshot, do: GenServer.call(__MODULE__, :snapshot)

  @spec status() :: map()
  def status, do: GenServer.call(__MODULE__, :status)

  # ────────────────────────────────────────────────────────────────────────────
  # GenServer
  # ────────────────────────────────────────────────────────────────────────────

  @impl true
  def init(_state) do
    state = default_state()

    state =
      case warm_start_from_db(state) do
        {:ok, s} -> s
        _ -> state
      end

    {:ok, state}
  end

  defp handle_encode_call(slate, meta_in, from, state, trace?) do
    at = System.system_time(:millisecond)

    norms =
      slate
      |> Normalize.extract_norms_from_any()
      |> Enum.reject(&Normalize.empty?/1)
      |> MapSet.new()

    meta = enrich_meta_with_emotion(meta_in)
    ep = %{slate: slate, meta: meta, norms: norms}

    window1 = Window.append_or_refresh_head(state.window, ep, state.window_keep)

    state1 =
      state
      |> Map.put(:window, window1)
      |> Map.put(:last, ep)
      |> Map.put(:last_at, at)

    maybe_persist(ep, state1)

    write_meas = %{
      count: 1,
      window_size: length(window1),
      norms_count: MapSet.size(norms)
    }

    write_meta = %{
      at: at,
      window_keep: state.window_keep,
      meta: meta
    }

    Telemetry.emit_write(write_meas, write_meta)
    Telemetry.maybe_echo_to_caller(from, [:brain, :hippocampus, :write], write_meas, write_meta)

    reply = if trace?, do: {:ok, ep, at}, else: :ok
    {:reply, reply, state1}
  end

  @impl true
  def handle_call({:encode, slate, meta_in}, from, state),
    do: handle_encode_call(slate, meta_in, from, state, false)

  @impl true
  def handle_call({:encode, slate, meta_in, :trace}, from, state),
    do: handle_encode_call(slate, meta_in, from, state, true)

  @impl true
  def handle_call({:encode_verified_fact, slate, meta_in}, from, state) do
    at = System.system_time(:millisecond)

    norms =
      slate
      |> Normalize.extract_norms_from_any()
      |> Enum.reject(&Normalize.empty?/1)
      |> MapSet.new()

    meta = enrich_meta_with_emotion(meta_in)
    episode = %{slate: slate, meta: meta, norms: norms}

    result =
      try do
        :ok = Writer.insert_row!(episode)
        :ok
      rescue
        error ->
          Logger.warning("[Hippocampus] verified fact write failed: #{Exception.message(error)}")
          {:error, :not_persisted}
      catch
        :exit, _reason -> {:error, :not_persisted}
        _, _reason -> {:error, :not_persisted}
      end

    case result do
      :ok ->
        window = Window.append_or_refresh_head(state.window, episode, state.window_keep)

        next =
          state
          |> Map.put(:window, window)
          |> Map.put(:last, episode)
          |> Map.put(:last_at, at)

        measurements = %{count: 1, window_size: length(window), norms_count: MapSet.size(norms)}
        metadata = %{at: at, window_keep: state.window_keep, meta: meta}
        Telemetry.emit_write(measurements, metadata)
        Telemetry.maybe_echo_to_caller(from, [:brain, :hippocampus, :write], measurements, metadata)
        {:reply, {:ok, episode, at}, next}

      {:error, _} = error ->
        {:reply, error, state}
    end
  end

  @impl true
  def handle_call({:encode_user_observation, slate, meta_in}, from, state) do
    at = System.system_time(:millisecond)
    norms =
      slate
      |> Normalize.extract_norms_from_any()
      |> Enum.reject(&Normalize.empty?/1)
      |> MapSet.new()

    meta = enrich_meta_with_emotion(meta_in)
    episode = %{slate: slate, meta: meta, norms: norms}

    try do
      :ok = Writer.insert_row!(episode)
      window = Window.append_or_refresh_head(state.window, episode, state.window_keep)

      next =
        state
        |> Map.put(:window, window)
        |> Map.put(:last, episode)
        |> Map.put(:last_at, at)

      measurements = %{count: 1, window_size: length(window), norms_count: MapSet.size(norms)}
      metadata = %{at: at, window_keep: state.window_keep, meta: meta}
      Telemetry.emit_write(measurements, metadata)
      Telemetry.maybe_echo_to_caller(from, [:brain, :hippocampus, :write], measurements, metadata)
      {:reply, {:ok, episode, at}, next}
    rescue
      error ->
        Logger.warning("[Hippocampus] user observation write failed: #{Exception.message(error)}")
        {:reply, {:error, :not_persisted}, state}
    catch
      :exit, _ -> {:reply, {:error, :not_persisted}, state}
      _, _ -> {:reply, {:error, :not_persisted}, state}
    end
  end

  @impl true
  def handle_call({:user_observation, owner, key}, _from, state) do
    observation =
      try do
        if Code.ensure_loaded?(Db.Episode) and
             function_exported?(Db.Episode, :latest_user_spatial, 2) do
          Db.Episode.latest_user_spatial(owner, key)
        end
      rescue
        _ -> nil
      catch
        :exit, _ -> nil
        _, _ -> nil
      end

    {:reply, observation, state}
  end

  @impl true
  def handle_call({:user_observation_history, owner, key, limit}, _from, state) do
    result =
      try do
        Db.Episode.user_spatial_history(owner, key, limit)
      rescue
        _ -> []
      catch
        :exit, _ -> []
      end

    {:reply, result, state}
  end

  @impl true
  def handle_call({:user_event, owner, entity_key, relation}, _from, state) do
    result =
      try do
        Db.Episode.latest_user_event(owner, entity_key, relation)
      rescue
        _ -> nil
      catch
        :exit, _ -> nil
      end

    {:reply, result, state}
  end

  @impl true
  def handle_call({:spatial_actor, owner, predicate, position, location}, _from, state) do
    result =
      try do
        Db.Episode.spatial_actor(owner, predicate, position, location)
      rescue
        _ -> nil
      catch
        :exit, _ -> nil
      end

    {:reply, result, state}
  end

  @impl true
  def handle_call({:action_actor, owner, surface_predicate, patient}, _from, state) do
    result =
      try do
        Db.Episode.action_actor(owner, surface_predicate, patient)
      rescue
        _ -> nil
      catch
        :exit, _ -> nil
      end

    {:reply, result, state}
  end

  @impl true
  def handle_call({:unique_action, owner, entity_key}, _from, state) do
    result =
      try do
        Db.Episode.unique_action(owner, entity_key)
      rescue
        _ -> nil
      catch
        :exit, _ -> nil
      end

    {:reply, result, state}
  end

  @impl true
  def handle_call({:user_event_history, owner, entity_key, limit}, _from, state) do
    results =
      try do
        Db.Episode.user_event_history(owner, entity_key, limit)
      rescue
        _ -> []
      catch
        :exit, _ -> []
      end

    {:reply, results, state}
  end

  @impl true
  def handle_call({:recall, cues, opts}, from, state) do
    {results, meas, meta} = do_recall(cues, state, opts)

    Telemetry.emit_recall(meas, meta)

    Telemetry.maybe_echo_to_caller(
      from,
      [:brain, :hippocampus, :recall],
      meas,
      meta
    )

    {:reply, results, state}
  end

  @impl true
  def handle_call({:recall_self, cues, opts}, from, state) do
    limit = Map.get(opts, :limit) || Map.get(opts, :recall_limit) || state.opts.recall_limit

    candidate_limit =
      Map.get(opts, :candidate_limit) ||
        max(limit * 4, max(length(state.window), limit))

    {results, meas, meta} =
      do_recall(cues, state, Map.put(opts, :limit, candidate_limit))

    self_results =
      results
      |> Enum.filter(&self_memory_result?/1)
      |> Enum.take(limit)

    meas =
      meas
      |> Map.put(:returned, length(self_results))
      |> Map.put(:candidate_returned, length(results))
      |> Map.put(:top_score, top_score(self_results))

    meta =
      meta
      |> Map.put(:filter, :autobiographical_self_memory)
      |> Map.put(:candidate_limit, candidate_limit)

    Telemetry.emit_recall(meas, meta)

    Telemetry.maybe_echo_to_caller(
      from,
      [:brain, :hippocampus, :recall],
      meas,
      meta
    )

    {:reply, self_results, state}
  end

  @impl true
  def handle_call({:attach, si, opts}, _from, state) do
    # For attach we usually want to include head as well unless caller overrides.
    opts = Map.put_new(opts, :ignore_head, false)

    # Core.Recall.Execute supplies normalized lexical cues in opts[:cues].
    # The full SemanticInput is not a recall slate: Recall.cues_to_set/1
    # reads :winners, while SemanticInput typically carries :tokens instead.
    # Using the SI here silently produced an empty cue set and zero matches.
    cues = Map.get(opts, :cues) || si
    # P-047 activates relevance-first recall. Diagnostic comparisons remain
    # session-scoped; the existing live provenance and scope contracts are unchanged.
    shadow_enabled = Map.get(state.opts, :relevance_shadow_enabled, true) == true
    shadow_opts =
      opts
      |> Map.put(:relevance_shadow, shadow_enabled)
      |> Map.put(:relevance_shadow_session, Map.get(si, :session_id))

    {results, _meas, meta} = do_recall(cues, state, shadow_opts)

    receipt =
      cond do
        not shadow_enabled ->
          %{version: 2, status: :disabled, live_algorithm: Map.get(meta, :live_algorithm, :backend_specific)}

        true ->
          Map.get(meta, :relevance_shadow, %{
            version: 2, status: :backend_not_observed,
            live_algorithm: Map.get(meta, :live_algorithm, :backend_specific)
          })
      end

    # Retain only the latest bounded comparison for diagnostics. The selected
    # live results below follow the existing evidence attachment path.
    state = Map.put(state, :last_relevance_shadow, receipt)

    episodes =
      results
      |> Enum.map(&Evidence.ensure_winners_for_evidence/1)

    evidence = Map.get(si, :evidence, %{}) || %{}
    si2 = Map.put(si, :evidence, Map.put(evidence, :episodes, episodes))

    si2 =
      if Map.get(opts, :surface_shadow) == true do
        receipt =
          Brain.Hippocampus.SurfaceRecall.observe(
            Map.get(si, :sentence), Map.get(si, :session_id),
            state.window, length(episodes)
          )
          |> Brain.Hippocampus.SurfaceRecall.receipt()

        Map.put(si2, :hippocampal_recall_shadow, receipt)
      else
        si2
      end

    {:reply, si2, state}
  end

  @impl true
  def handle_call({:configure, opts}, _from, state) do
    opts =
      if Map.has_key?(opts, :relevance_shadow_weight) and not Map.has_key?(opts, :relevance_weight) do
        Map.put(opts, :relevance_weight, Map.get(opts, :relevance_shadow_weight))
      else
        opts
      end

    opts =
      if Map.has_key?(opts, :relevance_weight),
        do: Map.update!(opts, :relevance_weight, &Brain.Hippocampus.Scoring.relevance_weight/1),
        else: opts

    state1 = Map.update!(state, :opts, &Config.merge_opts(&1, opts))
    {:reply, :ok, state1}
  end

  @impl true
  def handle_call(:reset, _from, _state), do: {:reply, :ok, default_state()}

  @impl true
  def handle_call(:snapshot, _from, state), do: {:reply, state, state}

  @impl true
  def handle_call(:status, _from, state) do
    pid = Process.whereis(__MODULE__)

    {:reply,
     %{
       pid: pid,
       running?: is_pid(pid),
       window_keep: state.window_keep,
       window_len: length(state.window),
       last_at: state.last_at,
       opts: state.opts
     }, state}
  end

  @impl true
  def handle_call({:fact, key}, _from, state) do
    value = find_fact_in_window(state.window, key) || find_fact_in_db(key)
    {:reply, value, state}
  end

  defp find_fact_in_window(window, key) when is_list(window) do
    # window is newest-first; return first match
    Enum.find_value(window, fn {_at, ep} ->
      if fact_episode?(ep, key), do: fact_value(ep), else: nil
    end)
  end

  defp find_fact_in_window(_window, _key), do: nil

  defp find_fact_in_db(key) when is_atom(key) or is_binary(key) do
    cond do
      Code.ensure_loaded?(Db.Episode) and
          function_exported?(Db.Episode, :latest_user_fact, 1) ->
        Db.Episode.latest_user_fact(key)

      Code.ensure_loaded?(Db.Episode) and function_exported?(Db.Episode, :recent, 1) ->
        Db.Episode.recent(@boot_warm_limit)
        |> Enum.find_value(fn row ->
          row
          |> db_row_to_episode()
          |> fact_from_episode(key)
        end)

      true ->
        nil
    end
  end

  defp find_fact_in_db(_key), do: nil

  defp fact_from_episode(ep, key) do
    if fact_episode?(ep, key), do: fact_value(ep), else: nil
  end

  defp fact_episode?(%{meta: meta, slate: slate}, key) do
    tags = List.wrap(meta[:tags] || meta["tags"] || slate[:tags] || slate["tags"] || [])

    not self_fact_episode?(meta, slate, tags) and
      (fact_key?(meta, key) or fact_key?(slate, key) or fact_key_from_si?(slate, key) or
         Enum.any?(tags, fn t ->
           s = if is_atom(t), do: Atom.to_string(t), else: to_string(t)
           normalize_fact_key(s) == normalize_fact_key(key)
         end))
  end

  defp fact_episode?(_ep, _key), do: false

  defp self_fact_episode?(meta, slate, tags) do
    subject = meta[:subject] || meta["subject"] || slate[:subject] || slate["subject"]

    truthy_meta?(meta, :self?) or truthy_meta?(meta, :autobiographical?) or
      truthy_meta?(slate, :self?) or truthy_meta?(slate, :autobiographical?) or
      normalize_subject(subject) == "symbrella" or
      Enum.any?(tags, fn tag ->
        tag = tag |> to_string() |> String.downcase()
        tag in ["self", "self_memory", "autobiographical"]
      end)
  end

  defp normalize_subject(nil), do: nil

  defp normalize_subject(subject) do
    subject
    |> to_string()
    |> String.downcase()
    |> String.trim()
  end

  defp fact_value(%{meta: meta} = ep) do
    meta[:value] || meta["value"] || fact_value_from_si(ep)
  end

  defp fact_value(_), do: nil

  defp fact_value_from_si(%{slate: slate}) do
    si = slate[:si] || slate["si"] || %{}

    get_in(si, [:meta, :value]) ||
      get_in(si, ["meta", "value"]) ||
      get_in(si, ["meta", :value]) ||
      get_in(si, [:meta, "value"]) ||
      get_in(si, [:episode, :meta, :value]) ||
      get_in(si, ["episode", "meta", "value"]) ||
      get_in(si, ["episode", "meta", :value]) ||
      get_in(si, [:episode, "meta", "value"])
  end

  defp fact_value_from_si(_), do: nil

  defp fact_key?(map, key) when is_map(map) and (is_atom(key) or is_binary(key)) do
    value = Map.get(map, :key) || Map.get(map, "key")
    normalize_fact_key(value) == normalize_fact_key(key)
  end

  defp fact_key?(_, _), do: false

  defp fact_key_from_si?(%{si: si}, key), do: fact_key_from_si?(si, key)
  defp fact_key_from_si?(%{"si" => si}, key), do: fact_key_from_si?(si, key)

  defp fact_key_from_si?(si, key) when is_map(si) and (is_atom(key) or is_binary(key)) do
    value =
      get_in(si, [:meta, :key]) ||
        get_in(si, ["meta", "key"]) ||
        get_in(si, ["meta", :key]) ||
        get_in(si, [:meta, "key"]) ||
        get_in(si, [:episode, :meta, :key]) ||
        get_in(si, ["episode", "meta", "key"]) ||
        get_in(si, ["episode", "meta", :key]) ||
        get_in(si, [:episode, "meta", "key"])

    normalize_fact_key(value) == normalize_fact_key(key)
  end

  defp fact_key_from_si?(_, _), do: false

  defp normalize_fact_key(nil), do: nil

  defp normalize_fact_key(key) do
    key
    |> to_string()
    |> String.trim()
    |> String.downcase()
    |> String.replace(~r/[^a-z0-9]+/, "_")
    |> String.trim("_")
    |> case do
      "" -> nil
      value -> value
    end
  end

  defp self_memory_result?(%{episode: %{meta: meta, slate: slate}}) do
    self_memory_meta?(meta) or self_memory_tags?(meta) or self_memory_tags?(slate)
  end

  defp self_memory_result?(_), do: false

  defp self_memory_meta?(meta) when is_map(meta) do
    truthy_meta?(meta, :self?) and truthy_meta?(meta, :autobiographical?)
  end

  defp self_memory_meta?(_), do: false

  defp truthy_meta?(meta, key) when is_atom(key) do
    Map.get(meta, key) == true or Map.get(meta, Atom.to_string(key)) == true
  end

  defp self_memory_tags?(map) when is_map(map) do
    tags =
      map
      |> tag_values()
      |> Enum.map(&tag_string/1)

    "self_memory" in tags and "autobiographical" in tags
  end

  defp self_memory_tags?(_), do: false

  defp tag_values(map) when is_map(map) do
    List.wrap(Map.get(map, :tags) || Map.get(map, "tags") || [])
  end

  defp tag_string(tag) when is_binary(tag), do: tag |> String.trim() |> String.downcase()
  defp tag_string(tag) when is_atom(tag), do: tag |> Atom.to_string() |> tag_string()
  defp tag_string(tag), do: tag |> to_string() |> tag_string()

  defp top_score([%{score: score} | _]) when is_float(score), do: score
  defp top_score([%{score: score} | _]) when is_integer(score), do: score * 1.0
  defp top_score(_), do: 0.0

  defp normalize_self_kind(kind) when is_atom(kind),
    do: kind |> Atom.to_string() |> normalize_self_kind()

  defp normalize_self_kind(kind) when is_binary(kind) do
    kind
    |> String.trim()
    |> String.downcase()
    |> String.replace(~r/[^a-z0-9_:-]+/, "_")
    |> case do
      "" -> "self_event"
      value -> value
    end
  end

  defp self_memory_winners(kind, payload) do
    payload_terms =
      payload
      |> Map.take([:goal, :restore_reason, :target, :focus, :event])
      |> Map.values()
      |> Enum.map(&to_string/1)
      |> Enum.reject(&(&1 == ""))

    ["symbrella", "self", "self_memory", "autobiographical", kind | payload_terms]
    |> Enum.uniq()
    |> Enum.map(fn lemma ->
      %{id: "#{lemma}|self_memory|0", lemma: lemma}
    end)
  end

  # ────────────────────────────────────────────────────────────────────────────
  # Warm start: rehydrate window from DB
  # ────────────────────────────────────────────────────────────────────────────

  defp warm_start_from_db(state) do
    if Code.ensure_loaded?(Db.Episode) and function_exported?(Db.Episode, :recent, 1) do
      try do
        rows = Db.Episode.recent(@boot_warm_limit)
        keep = Map.get(state, :window_keep, 300)
        window1 =
          rows
          |> Enum.map(&db_row_to_episode/1)
          |> Window.restore_persisted(keep)

        Logger.info("[Hippocampus] warm_start loaded=#{length(window1)} rows=#{length(rows)} keep=#{keep}")
        {:ok, Map.put(state, :window, window1)}
      rescue
        e ->
          Logger.warning("[Hippocampus] warm_start failed: #{Exception.message(e)}")
          {:error, :warm_start_failed}
      catch
        :exit, reason ->
          Logger.warning("[Hippocampus] warm_start exit: #{inspect(reason)}")
          {:error, :warm_start_exit}
      end
    else
      {:error, :no_db_recent}
    end
  end

  # Keep this pure adapter inspectable in tests: row.si is a VIRTUAL field
  # and is empty after database reads. Durable pointer metadata is in row.meta.
  @doc false
  def db_row_to_episode(row) do
    tokens = List.wrap(Map.get(row, :tokens) || [])

    norms =
      tokens
      |> Enum.reject(&Normalize.empty?/1)
      |> MapSet.new()

    si = Map.get(row, :si) || %{}
    tags = Map.get(row, :tags) || []
    persisted_meta =
      case Map.get(row, :meta) do
        %{} = meta -> meta
        _ -> %{}
      end

    meta_key =
      get_in(si, ["meta", "key"]) ||
        get_in(si, [:meta, :key]) ||
        get_in(si, ["meta", :key]) ||
        get_in(si, [:meta, "key"]) ||
        get_in(si, ["episode", "meta", "key"]) ||
        get_in(si, [:episode, :meta, :key]) ||
        get_in(si, ["episode", "meta", :key]) ||
        get_in(si, [:episode, "meta", "key"]) ||
        Map.get(persisted_meta, "key") ||
        Map.get(persisted_meta, :key)

    # Restore compact semantic-association markers from the persisted
    # episode meta. They are retrieval pointers only, never verified facts.
    semantic_kind =
      Map.get(persisted_meta, "kind") || Map.get(persisted_meta, :kind)

    meta_value =
      get_in(si, ["meta", "value"]) ||
        get_in(si, [:meta, :value]) ||
        get_in(si, ["meta", :value]) ||
        get_in(si, [:meta, "value"]) ||
        get_in(si, ["episode", "meta", "value"]) ||
        get_in(si, [:episode, :meta, :value]) ||
        get_in(si, ["episode", "meta", :value]) ||
        get_in(si, [:episode, "meta", "value"]) ||
        Map.get(persisted_meta, "value") ||
        Map.get(persisted_meta, :value)

    %{
      slate: %{
        tags: tags,
        si: si,
        tokens: tokens
      },
      meta: %{
        source: :db,
        episode_id: Map.get(row, :id),
        inserted_at: Map.get(row, :inserted_at),
        # These fields are persisted as dedicated columns by Db.Episode.
        # Restore them so Core.Response.Context can enforce session provenance
        # and expose a bounded recollection after a cold restart.
        session_id: Map.get(row, :session_id),
        sentence: Map.get(row, :sentence),
        tags: tags,
        kind: semantic_kind,
        key: meta_key,
        value: meta_value
      },
      norms: norms
    }
  end

  # ────────────────────────────────────────────────────────────────────────────
  # Recall
  # ────────────────────────────────────────────────────────────────────────────

  defp do_recall(cues0, state, opts) do
    cue_input = cues0
    cues = cue_map(cues0)

    source = Map.get(opts, :source) || Map.get(opts, :recall_source) || :memory
    limit = Map.get(opts, :limit) || Map.get(opts, :recall_limit) || state.opts.recall_limit

    ignore_head =
      case {Map.get(opts, :ignore_head, :auto), cue_input} do
        {:auto, cues} when is_list(cues) -> :never
        {v, _} -> v
      end

    min_jaccard = Map.get(opts, :min_jaccard, state.opts.min_jaccard)
    half_life_ms = Map.get(opts, :half_life_ms, state.opts.half_life_ms)
    scope = Map.get(opts, :scope)
    relevance_weight =
      Map.get(opts, :relevance_weight,
        Map.get(opts, :relevance_shadow_weight,
          Map.get(state.opts, :relevance_weight, Map.get(state.opts, :relevance_shadow_weight, 0.85))))

    base_meta = %{
      source: source,
      limit: limit,
      ignore_head: ignore_head,
      min_jaccard: min_jaccard,
      half_life_ms: half_life_ms,
      scope: scope,
      window_len: length(state.window)
    }

    case normalize_source(source) do
      :db ->
        results =
          DB.recall(
            cues: cues,
            embedding: Map.get(opts, :embedding),
            limit: limit,
            half_life_ms: half_life_ms,
            min_jaccard: min_jaccard,
            scope: scope,
            window: state.window
          )

        meas = %{
          cue_count: length(Normalize.extract_norms_from_any(cues)),
          window_size: length(state.window),
          returned: length(results),
          top_score:
            case results do
              [%{score: s} | _] -> s
              _ -> 0.0
            end
        }

        {results, meas, base_meta}

      :hybrid ->
        {memory_results, memory_meas, memory_meta} =
          Recall.run(cues, state.window,
            limit: limit,
            half_life_ms: half_life_ms,
            min_jaccard: min_jaccard,
            scope: scope,
            ignore_head: ignore_head,
            relevance_shadow: Map.get(opts, :relevance_shadow, false),
            relevance_shadow_session: Map.get(opts, :relevance_shadow_session),
            relevance_weight: relevance_weight
          )

        db_results =
          case Map.get(opts, :embedding) do
            nil ->
              []

            embedding ->
              DB.recall(
                cues: cues,
                embedding: embedding,
                limit: limit,
                half_life_ms: half_life_ms,
                min_jaccard: min_jaccard,
                scope: scope,
                window: state.window,
                hybrid?: true
              )
          end

        results =
          (memory_results ++ db_results)
          |> Enum.sort_by(fn r -> {Map.get(r, :score, 0.0), Map.get(r, :at, 0)} end, :desc)
          |> Enum.take(limit)

        meas = %{
          cue_count:
            Map.get(memory_meas, :cue_count, length(Normalize.extract_norms_from_any(cues))),
          window_size: length(state.window),
          returned: length(results),
          memory_returned: length(memory_results),
          db_returned: length(db_results),
          top_score:
            case results do
              [%{score: s} | _] -> s
              _ -> 0.0
            end
        }

        meta = Map.merge(base_meta, Map.put(memory_meta, :hybrid_db?, db_results != []))
        {results, meas, meta}

      _ ->
        {results, meas, dbg_meta} =
          Recall.run(cues, state.window,
            limit: limit,
            half_life_ms: half_life_ms,
            min_jaccard: min_jaccard,
            scope: scope,
            ignore_head: ignore_head,
            relevance_shadow: Map.get(opts, :relevance_shadow, false),
            relevance_shadow_session: Map.get(opts, :relevance_shadow_session),
            relevance_weight: relevance_weight
          )

        {results, meas, Map.merge(base_meta, dbg_meta)}
    end
  end

  # Explicit nonempty cues always take precedence. A token-bearing
  # SemanticInput isn't a %{winners: ...} recall slate, so derive normalized
  # lexical cues when callers provide an empty list (or no :cues option).
  # Preserve older map-shaped winner slates unchanged.
  defp attachment_cues(si, opts) do
    case Map.get(opts, :cues) do
      cues when is_list(cues) and cues != [] ->
        cues

      %{} = cues when map_size(cues) > 0 ->
        cues

      _ ->
        if has_winners?(si) do
          si
        else
          tokens = Map.get(si, :tokens) || Map.get(si, "tokens") || []
          extracted = Normalize.extract_norms_from_any(%{tokens: tokens})
          if extracted == [], do: si, else: extracted
        end
    end
  end

  defp has_winners?(si) do
    case Map.get(si, :winners) || Map.get(si, "winners") do
      [_ | _] -> true
      _ -> false
    end
  end

  defp cue_map(%_{} = struct), do: Map.from_struct(struct)
  defp cue_map(%{} = map), do: map
  defp cue_map(other), do: other

  defp normalize_source(src) when is_atom(src), do: src

  defp normalize_source(src) when is_binary(src) do
    case String.downcase(String.trim(src)) do
      "memory" -> :memory
      "db" -> :db
      "hybrid" -> :hybrid
      _ -> :memory
    end
  end

  defp normalize_source(_), do: :memory

  # ────────────────────────────────────────────────────────────────────────────
  # Persistence boundary
  # ────────────────────────────────────────────────────────────────────────────

  defp maybe_persist(ep, state) do
    # state.opts is a MAP; Writer expects keyword (and now normalizes anyway, but keep it clean)
    kw_opts = Enum.into(state.opts || %{}, [])

    # Force persist for explicit facts if Writer is configured to gate persistence.
    kw_opts =
      if is_map(ep.meta) and (ep.meta[:kind] == :fact or "fact" in List.wrap(ep.meta[:tags])) do
        Keyword.put(kw_opts, :persist, true)
      else
        kw_opts
      end

    _ = Writer.maybe_persist(ep, kw_opts)
    :ok
  end

  # ────────────────────────────────────────────────────────────────────────────
  # Meta enrichment (emotion header) — safe
  # ────────────────────────────────────────────────────────────────────────────

  defp enrich_meta_with_emotion(meta) when is_map(meta) do
    has_emotion? =
      case meta[:emotion] || meta["emotion"] do
        %{} -> true
        _ -> false
      end

    if has_emotion? do
      meta
    else
      snap =
        if Code.ensure_loaded?(Brain.MoodCore) and
             function_exported?(Brain.MoodCore, :snapshot, 0) do
          try do
            Brain.MoodCore.snapshot()
          rescue
            _ -> %{}
          catch
            :exit, _ -> %{}
          end
        else
          %{}
        end

      levels = Map.get(snap, :levels) || %{}
      indices = Map.get(snap, :mood) || Map.get(snap, :mood_indices) || %{}
      latents = Map.get(snap, :latents) || %{}
      tone_hint = Map.get(snap, :tone_hint) || Map.get(snap, :tone) || :neutral

      tone_from_meta = meta[:tone_reaction] || meta["tone_reaction"] || tone_hint

      header = %{
        tone_reaction: tone_from_meta,
        latents: latents,
        mood_levels: levels,
        mood_indices: indices
      }

      meta
      |> Map.put(:emotion, header)
      |> Map.put(:tone_reaction, header.tone_reaction)
      |> Map.put(:latents, header.latents)
    end
  end

  defp enrich_meta_with_emotion(other), do: other

  # ────────────────────────────────────────────────────────────────────────────
  # Defaults / opts normalization
  # ────────────────────────────────────────────────────────────────────────────

  defp default_state do
    defaults = Config.defaults()

    %{
      window_keep: defaults.window_keep,
      window: [],
      last: nil,
      last_at: nil,
      last_relevance_shadow: %{version: 2, mode: :live_relevance_first, status: :not_observed},
      opts: %{
        window_keep: defaults.window_keep,
        half_life_ms: defaults.half_life_ms,
        recall_limit: defaults.recall_limit,
        min_jaccard: defaults.min_jaccard,
        recall_source: defaults.recall_source,
        relevance_shadow_enabled: true,
        relevance_weight: 0.85
      }
    }
  end

  defp normalize_opts(opts) when is_list(opts), do: Map.new(opts)
  defp normalize_opts(%{} = opts), do: opts
  defp normalize_opts(_), do: %{}
end
