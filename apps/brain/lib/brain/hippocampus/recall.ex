defmodule Brain.Hippocampus.Recall do
  @moduledoc """
  Recall pipeline: resolve `ignore_head`, scope filter, relevance-first scoring,
  duplicate expansion, and top-k selection.

  Implementation notes:

    • Uses the episode's `norms` field as the canonical token set.
    • Builds cue sets from simple string / slate fields (lemma/norm/word/id).
    • Jaccard is computed locally via `MapSet` intersection/union.
    • Recency weight is delegated to `Brain.Hippocampus.Scoring.recency_factor/2`.
    • Scope filtering honors simple metadata maps (including nested `:scope` maps).
  """

  alias Brain.Hippocampus.{Scoring, Dup}

  @type episode :: %{slate: map(), meta: map(), norms: MapSet.t()}
  @type scored :: %{score: float(), at: non_neg_integer(), episode: episode()}

  @spec run([String.t()] | map(), [{non_neg_integer(), episode()}], keyword()) ::
          {[scored()], map(), map()}
  def run(cues, window, opts) when (is_list(cues) or is_map(cues)) and is_list(window) do
    # Window timestamps and persisted episode timestamps are Unix milliseconds.
    now = System.system_time(:millisecond)
    limit = Keyword.get(opts, :limit, 3)
    half_life = Keyword.get(opts, :half_life_ms, 300_000)
    min_jacc = Keyword.get(opts, :min_jaccard, 0.0)
    scope_opt = Keyword.get(opts, :scope, nil)
    ignore_opt = Keyword.get(opts, :ignore_head, :auto)
    weight = Scoring.relevance_weight(Keyword.get(opts, :relevance_weight,
      Keyword.get(opts, :relevance_shadow_weight, 0.85)))

    cues_set = cues_to_set(cues)

    scan_window =
      case resolve_ignore_head(window, ignore_opt, cues_set) do
        {:ok, list} -> list
        _ -> window
      end

    base_scored =
      if MapSet.size(cues_set) == 0 do
        []
      else
        for {at, ep} <- scan_window,
            scope_match?(ep.meta, scope_opt),
            ep_set = episode_set(ep),
            jacc = jaccard(cues_set, ep_set),
            jacc >= min_jacc,
            age = max(now - at, 0),
            rec = Scoring.recency_factor(age, half_life),
            score = Scoring.relevance_first_score(jacc, rec, weight),
            score > 0.0 do
          %{score: score, at: at, episode: ep}
        end
        # deterministic: sort by score, then by timestamp (newer first on ties)
        |> Enum.sort_by(fn %{score: s, at: at} -> {s, at} end, :desc)
      end

    scored =
      base_scored
      |> Enum.flat_map(fn r -> List.duplicate(r, Dup.dup_count(r.episode)) end)
      |> Enum.take(limit)

    meas = %{
      cue_count: MapSet.size(cues_set),
      window_size: length(window),
      returned: length(scored),
      top_score:
        case scored do
          [%{score: s} | _] -> s
          _ -> 0.0
        end
    }

    meta_map = %{
      limit: limit,
      half_life_ms: half_life,
      min_jaccard: min_jacc,
      ignore_head: ignore_opt,
      scoped?: scope_opt != nil,
      live_algorithm: :relevance_first,
      relevance_weight: weight,
      recency_weight: 1.0 - weight
    }

    # Compare the legacy and active scores for the current conversation.
    # Disabling comparison does not disable the live scoring algorithm.
    meta_map =
      if Keyword.get(opts, :relevance_shadow, false) do
        receipt =
          relevance_shadow(scan_window, cues_set, now, half_life, min_jacc,
            scope_opt, limit, opts, weight, scored)

        Map.put(meta_map, :relevance_shadow, receipt)
      else
        meta_map
      end

    {scored, meas, meta_map}
  end

  # The observer deliberately compares unique window entries before duplicate
  # expansion. Only numeric/opaque diagnostic fields leave this function.
  defp relevance_shadow(window, cues, now, half_life, min_jacc, scope, limit, opts, weight, scored) do
    session = Keyword.get(opts, :relevance_shadow_session)
    display_limit = min(limit, 10)

    base = %{
      version: 2,
      mode: :live_relevance_first,
      live_influence: :applied_to_memory_ranking,
      live_algorithm: :relevance_first,
      live_returned_count: length(scored),
      comparison_scope: :same_session,
      candidate_source: :active_memory_window,
      age_basis: :window_timestamp_restored_from_db_on_boot,
      rank_basis: :unique_entries_before_duplicate_expansion,
      captured_at_ms: now,
      half_life_ms: half_life,
      min_jaccard: min_jacc,
      relevance_weight: weight,
      recency_weight: 1.0 - weight,
      display_limit: display_limit
    }

    cond do
      not (is_binary(session) and byte_size(session) in 1..256 and String.valid?(session) and
             String.trim(session) != "") ->
        Map.put(base, :status, :no_session)

      MapSet.size(cues) == 0 ->
        Map.put(base, :status, :no_cues)

      true ->
        candidates =
          window
          |> Enum.with_index(1)
          |> Enum.flat_map(fn {{at, ep}, index} ->
            if scope_match?(ep.meta, scope) and fetch_meta(ep.meta, :session_id) == session do
              relevance = jaccard(cues, episode_set(ep))

              if relevance > 0.0 and relevance >= min_jacc do
                age = max(now - at, 0)
                decay = Scoring.recency_factor(age, half_life)
                live_index = Enum.find_index(scored, fn result ->
                  result.at == at and result.episode == ep
                end)

                [%{
                  live_returned_rank: if(is_nil(live_index), do: nil, else: live_index + 1),
                  window_index: index,
                  episode_id: diagnostic_episode_id(ep.meta),
                  at_ms: at,
                  age_ms: age,
                  relevance: relevance,
                  recency_factor: decay,
                  legacy_score: relevance * decay,
                  proposed_score: Scoring.relevance_first_score(relevance, decay, weight),
                  active_score: Scoring.relevance_first_score(relevance, decay, weight)
                }]
              else
                []
              end
            else
              []
            end
          end)

        legacy =
          candidates
          |> Enum.filter(&(&1.legacy_score > 0.0))
          |> Enum.sort_by(&{&1.legacy_score, &1.at_ms}, :desc)
          |> Enum.with_index(1)

        proposed =
          candidates
          |> Enum.filter(&(&1.proposed_score > 0.0))
          |> Enum.sort_by(&{&1.proposed_score, &1.at_ms}, :desc)
          |> Enum.with_index(1)

        legacy_ranks = Map.new(legacy, fn {c, rank} -> {c.window_index, rank} end)
        proposed_ranks = Map.new(proposed, fn {c, rank} -> {c.window_index, rank} end)
        legacy_top = legacy |> Enum.take(display_limit) |> Enum.map(fn {c, _} -> c.window_index end)
        proposed_top = proposed |> Enum.take(display_limit) |> Enum.map(fn {c, _} -> c.window_index end)

        rows =
          (Enum.take(proposed, display_limit) ++ Enum.take(legacy, display_limit))
          |> Enum.uniq_by(fn {c, _} -> c.window_index end)
          |> Enum.map(fn {c, _} ->
            Map.merge(c, %{
              legacy_rank: Map.get(legacy_ranks, c.window_index),
              proposed_rank: Map.get(proposed_ranks, c.window_index)
            })
          end)

        Map.merge(base, %{
          status: if(candidates == [], do: :no_candidates, else: :compared),
          candidate_count: length(candidates),
          legacy_top: legacy_top,
          proposed_top: proposed_top,
          top_changed?: legacy_top != proposed_top,
          active_top: proposed_top,
          candidates: rows
        })
    end
  rescue
    # A diagnostic calculation must never cause live recall to fail.
    _ -> %{version: 2, mode: :live_relevance_first,
      live_influence: :applied_to_memory_ranking, status: :failed}
  end

  defp diagnostic_episode_id(meta) do
    case fetch_meta(meta, :episode_id) do
      id when is_integer(id) and id > 0 -> id
      _ -> nil
    end
  end

  # ───────────────────── ignore_head resolution ─────────────────────

  @spec resolve_ignore_head(
          [{non_neg_integer(), episode()}],
          :auto | :always | :never | boolean(),
          MapSet.t()
        ) ::
          {:ok, [{non_neg_integer(), episode()}]}
  def resolve_ignore_head(window, ignore_opt, cues_set) when is_list(window) do
    case normalize_ignore(ignore_opt) do
      :never ->
        {:ok, window}

      :always ->
        case window do
          [_head | tail] -> {:ok, tail}
          [] -> {:ok, []}
        end

      :auto ->
        case window do
          [head = {_, ep} | tail] ->
            # If the head episode's norm set exactly matches the cue set,
            # treat it as the "current context" and ignore it for recall.
            head_set = episode_set(ep)

            if MapSet.equal?(head_set, cues_set) do
              {:ok, tail}
            else
              {:ok, [head | tail]}
            end

          [] ->
            {:ok, []}
        end
    end
  end

  # ─────────────────────────── cues helpers ─────────────────────────

  # List-form cues (["alpha"], ["hello", "world"], etc.)
  defp cues_to_set(cues) when is_list(cues) do
    cues
    |> Enum.flat_map(&winner_terms/1)
    |> Enum.reject(&(&1 == ""))
    |> MapSet.new()
  end

  # Slate-style cues: e.g. %{winners: ["alpha"]} or %{winners: [%{lemma: "alpha"}]}
  defp cues_to_set(%{} = slate) do
    winners = slate[:winners] || slate["winners"] || []

    winners
    |> Enum.flat_map(&winner_terms/1)
    |> Enum.reject(&(&1 == ""))
    |> MapSet.new()
  end

  defp cues_to_set(_), do: MapSet.new()

  defp tokenize_term(nil), do: []

  defp tokenize_term(v) when is_binary(v) do
    v
    |> String.downcase()
    |> String.trim()
    |> String.split(~r/\s+/, trim: true)
  end

  defp tokenize_term(v) when is_atom(v), do: v |> Atom.to_string() |> tokenize_term()
  defp tokenize_term(v), do: v |> to_string() |> tokenize_term()

  # ───────────────────── episode token helpers ──────────────────────

  # Prefer the episode's `norms` MapSet if present.
  defp episode_set(%{norms: %MapSet{} = norms}), do: norms

  defp episode_set(%{norms: norms}) when is_list(norms),
    do: MapSet.new(norms)

  defp episode_set(%{slate: slate}) when is_map(slate) do
    winners = slate[:winners] || slate["winners"] || []

    winners
    |> Enum.flat_map(fn w ->
      [
        w[:lemma],
        w["lemma"],
        w[:norm],
        w["norm"],
        w[:word],
        w["word"],
        w[:id],
        w["id"]
      ]
    end)
    |> Enum.flat_map(&tokenize_term/1)
    |> Enum.reject(&(&1 == ""))
    |> MapSet.new()
  end

  defp episode_set(_), do: MapSet.new()

  defp jaccard(a, b) do
    inter = MapSet.intersection(a, b) |> MapSet.size()
    union = MapSet.union(a, b) |> MapSet.size()

    cond do
      union == 0 -> 0.0
      true -> inter / union
    end
  end

  # ─────────────────────────── scope helpers ────────────────────────

  defp scope_match?(meta, scope) when is_map(scope) and map_size(scope) > 0 and is_map(meta) do
    effective =
      case Map.get(meta, :scope) || Map.get(meta, "scope") do
        s when is_map(s) -> Map.merge(meta, s)
        _ -> meta
      end

    Enum.all?(scope, fn {k, v} -> fetch_meta(effective, k) == v end)
  end

  defp scope_match?(_meta, _scope), do: true

  defp fetch_meta(meta, key) when is_map(meta) do
    cond do
      is_atom(key) ->
        Map.get(meta, key) || Map.get(meta, Atom.to_string(key))

      is_binary(key) ->
        Map.get(meta, key) ||
          case Enum.find(meta, fn
                 {mk, _} when is_atom(mk) -> Atom.to_string(mk) == key
                 _ -> false
               end) do
            {_, v} -> v
            _ -> nil
          end

      true ->
        nil
    end
  end

  # ───────────────────────── option helpers ─────────────────────────

  defp normalize_ignore(true), do: :always
  defp normalize_ignore(false), do: :never
  defp normalize_ignore(:always), do: :always
  defp normalize_ignore(:never), do: :never
  defp normalize_ignore(:auto), do: :auto
  defp normalize_ignore(_unknown), do: :auto

  defp winner_terms(%{} = w) do
    primary =
      w[:lemma] ||
        w["lemma"] ||
        w[:norm] ||
        w["norm"] ||
        w[:word] ||
        w["word"]

    case primary do
      nil -> tokenize_term(w[:id] || w["id"])
      value -> tokenize_term(value)
    end
  end

  defp winner_terms(w) when is_binary(w) or is_atom(w), do: tokenize_term(w)
  defp winner_terms(_), do: []
end
