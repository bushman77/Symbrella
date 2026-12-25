# apps/brain/lib/brain/preferences.ex
defmodule Brain.Preferences do
  @moduledoc """
  Symbolic preference semantics for operator selection (P-069).

  Elixir re-implementation of the decision procedure Soar calls
  `run_preference_semantics`, ported from the architectural behavior documented
  in SoarSuite 9.6.5 (`Agents/default/simple.soar`,
  `Agents/default/selection/**`) rather than from its C++ kernel.

  ## Why this module exists

  Symbrella's existing selection paths are *numeric only*: `Brain.ActionSelector`
  sorts candidates by score, and `Brain.LIFG.CompetitionMetrics` measures margin
  and entropy over a softmax. A numeric slate can express exactly one kind of
  failure — "the top two are close" — so every unresolved decision collapses into
  a threshold judgement.

  Symbolic preferences let a decision fail in *distinguishable* ways:

    * two candidates are equally supported and nothing separates them (`:tie`)
    * the evidence is self-contradictory (`:conflict`)
    * a hard constraint cannot be satisfied (`:constraint_failure`)
    * nothing was proposed at all (`:no_change`)

  Those four outcomes are what `Brain.Impasse` turns into typed substates. A
  threshold cannot tell them apart; a preference lattice can.

  ## Preference types

  Unary (about one item):

    * `:acceptable`   — the item may be selected (Soar `+`)
    * `:reject`       — the item may not be selected (Soar `-`)
    * `:require`      — the item *must* be selected (Soar `!`)
    * `:prohibit`     — the item must *not* be selected (Soar `~`)
    * `:best`         — prefer over all unmarked items (Soar unary `>`)
    * `:worst`        — defer to all unmarked items (Soar unary `<`)
    * `:indifferent`  — no preference among indifferent items (Soar unary `=`)

  Binary (about an ordered pair):

    * `:better`          — `item` beats `other` (Soar binary `>`)
    * `:worse`           — `item` loses to `other` (Soar binary `<`)
    * `:indifferent_pair`— `item` and `other` are interchangeable (Soar binary `=`)

  Numeric:

    * `:numeric_indifferent` — indifferent with a scalar value, used for
      value-based selection (Soar numeric `=`). This is the bridge from
      Symbrella's existing scores.

  ## Decision order

  Faithful to Soar's ordering, which matters: a later stage can never
  resurrect an item an earlier stage removed.

      1. collect acceptables (a require implies acceptable)
      2. requires      -> winner, or :constraint_failure
      3. prohibits     -> removed
      4. rejects       -> removed
      5. empty slate   -> :no_change
      6. better/worse  -> drop dominated; all dominated -> :conflict
      7. best          -> keep best-marked if any survive
      8. worst         -> drop worst-marked if anything else survives
      9. one survivor  -> winner
     10. all mutually indifferent -> select by policy
     11. otherwise     -> :tie

  ## Purity

  This module has no process, no ETS, no DB, and no telemetry. It does not
  touch Working Memory and is not an admission gate: it reports a winner or an
  impasse and the caller decides what to do. `Brain.BasalGanglia` remains the
  canonical WM admission authority per SYMBRELLA_PROJECT_GUARDRAILS.md.
  """

  @type item :: term()

  @type pref :: %{
          required(:type) => pref_type(),
          required(:item) => item(),
          optional(:other) => item() | nil,
          optional(:value) => number() | nil,
          optional(:source) => term()
        }

  @type pref_type ::
          :acceptable
          | :reject
          | :require
          | :prohibit
          | :best
          | :worst
          | :indifferent
          | :better
          | :worse
          | :indifferent_pair
          | :numeric_indifferent

  @type impasse_type :: :tie | :conflict | :constraint_failure | :no_change

  @type impasse :: %{
          type: impasse_type(),
          attribute: :operator | :state,
          choices: :multiple | :none | :constraint_failure,
          items: [item()],
          item_count: non_neg_integer(),
          reason: atom()
        }

  @type trace :: [{atom(), term()}]

  @type result :: {:ok, item(), trace()} | {:impasse, impasse(), trace()}

  @unary [:acceptable, :reject, :require, :prohibit, :best, :worst, :indifferent]
  @binary [:better, :worse, :indifferent_pair]

  @doc """
  Resolve a preference slate to a single winner or a typed impasse.

  ## Options

    * `:attribute` — `:operator` (default) or `:state`; carried into the impasse
      so a substate can be named the way Soar names it.
    * `:indifferent_policy` — how to break mutual indifference:
      * `:first` (default) — highest numeric value, then first-seen. Deterministic,
        which is what reproducible benchmarks need.
      * `:random` — uniform among the indifferent set.
      * `{:softmax, temperature}` — Boltzmann over numeric values; falls back to
        `:first` when no numeric values are present.

  ## Examples

      iex> Brain.Preferences.resolve([
      ...>   %{type: :acceptable, item: :a},
      ...>   %{type: :acceptable, item: :b},
      ...>   %{type: :better, item: :a, other: :b}
      ...> ])
      ...> |> then(fn {:ok, winner, _trace} -> winner end)
      :a
  """
  @spec resolve([pref()], keyword()) :: result()
  def resolve(prefs, opts \\ [])

  def resolve(prefs, opts) when is_list(prefs) and is_list(opts) do
    attribute = attribute_opt(Keyword.get(opts, :attribute, :operator))
    policy = Keyword.get(opts, :indifferent_policy, :first)

    normalized =
      prefs
      |> Enum.filter(&valid?/1)
      |> Enum.map(&normalize/1)

    candidates = acceptable_items(normalized)

    trace = [{:candidates, candidates}]

    step_require(normalized, candidates, attribute, policy, trace)
  end

  def resolve(_prefs, _opts) do
    {:impasse, impasse(:no_change, :operator, :none, [], :invalid_slate), [{:candidates, []}]}
  end

  # ── 2. require ─────────────────────────────────────────────────────────────
  # A require overrides every other preference. Two distinct requires, or a
  # require on an item that is also prohibited or rejected, is unsatisfiable.

  defp step_require(prefs, candidates, attribute, policy, trace) do
    required = items_with(prefs, :require)
    prohibited = items_with(prefs, :prohibit)
    rejected = items_with(prefs, :reject)

    blocked = Enum.filter(required, fn item -> item in prohibited or item in rejected end)

    cond do
      required == [] ->
        step_remove(prefs, candidates, attribute, policy, [{:require, :none} | trace])

      length(required) > 1 ->
        {:impasse,
         impasse(:constraint_failure, attribute, :constraint_failure, required, :multiple_requires),
         [{:require, required} | trace]}

      blocked != [] ->
        {:impasse,
         impasse(:constraint_failure, attribute, :constraint_failure, blocked, :require_blocked),
         [{:require, required} | trace]}

      true ->
        winner = List.first(required)
        {:ok, winner, [{:selected_by, :require} | [{:require, required} | trace]]}
    end
  end

  # ── 3/4. prohibit and reject ───────────────────────────────────────────────

  defp step_remove(prefs, candidates, attribute, policy, trace) do
    prohibited = items_with(prefs, :prohibit)
    rejected = items_with(prefs, :reject)

    survivors =
      Enum.reject(candidates, fn item -> item in prohibited or item in rejected end)

    trace = [{:removed, %{prohibited: prohibited, rejected: rejected}} | trace]

    step_empty(prefs, survivors, attribute, policy, trace)
  end

  # ── 5. nothing left to choose from ─────────────────────────────────────────

  defp step_empty(prefs, survivors, attribute, policy, trace) do
    case survivors do
      [] ->
        {:impasse, impasse(:no_change, attribute, :none, [], :no_candidates), trace}

      [only] ->
        {:ok, only, [{:selected_by, :sole_candidate} | trace]}

      _ ->
        step_dominance(prefs, survivors, attribute, policy, trace)
    end
  end

  # ── 6. better / worse ──────────────────────────────────────────────────────
  # `worse` is stored as the inverse edge so dominance has one direction only.
  # If every survivor is dominated the betterness relation contains a cycle:
  # that is Soar's conflict impasse, and it is not expressible numerically.

  defp step_dominance(prefs, survivors, attribute, policy, trace) do
    edges = dominance_edges(prefs, survivors)

    dominated =
      survivors
      |> Enum.filter(fn item -> Enum.any?(edges, fn {_better, worse} -> worse == item end) end)

    undominated = Enum.reject(survivors, fn item -> item in dominated end)

    trace = [{:dominance, %{edges: edges, dominated: dominated}} | trace]

    cond do
      edges == [] ->
        step_best(prefs, survivors, attribute, policy, trace)

      undominated == [] ->
        {:impasse, impasse(:conflict, attribute, :multiple, survivors, :dominance_cycle), trace}

      match?([_only], undominated) ->
        {:ok, List.first(undominated), [{:selected_by, :dominance} | trace]}

      true ->
        step_best(prefs, undominated, attribute, policy, trace)
    end
  end

  defp dominance_edges(prefs, survivors) do
    prefs
    |> Enum.flat_map(fn pref ->
      case pref.type do
        :better -> [{pref.item, pref.other}]
        :worse -> [{pref.other, pref.item}]
        _ -> []
      end
    end)
    |> Enum.filter(fn {better, worse} ->
      better in survivors and worse in survivors and better != worse
    end)
    |> Enum.uniq()
  end

  # ── 7. best ────────────────────────────────────────────────────────────────

  defp step_best(prefs, survivors, attribute, policy, trace) do
    best = items_with(prefs, :best)
    kept = Enum.filter(survivors, fn item -> item in best end)

    case kept do
      [] -> step_worst(prefs, survivors, attribute, policy, trace)
      [only] -> {:ok, only, [{:selected_by, :best} | trace]}
      _ -> step_worst(prefs, kept, attribute, policy, [{:best, kept} | trace])
    end
  end

  # ── 8. worst ───────────────────────────────────────────────────────────────

  defp step_worst(prefs, survivors, attribute, policy, trace) do
    worst = items_with(prefs, :worst)
    kept = Enum.reject(survivors, fn item -> item in worst end)

    eliminated? = kept != [] and length(kept) < length(survivors)

    survivors =
      case kept do
        [] -> survivors
        _ -> kept
      end

    trace = [{:worst, worst} | trace]

    reason = if eliminated?, do: :worst_elimination, else: :sole_survivor

    case survivors do
      [only] -> {:ok, only, [{:selected_by, reason} | trace]}
      _ -> step_indifference(prefs, survivors, attribute, policy, trace)
    end
  end

  # ── 10/11. indifference, else tie ──────────────────────────────────────────

  defp step_indifference(prefs, survivors, attribute, policy, trace) do
    if mutually_indifferent?(prefs, survivors) do
      winner = select_indifferent(prefs, survivors, policy)
      {:ok, winner, [{:selected_by, {:indifferent, policy}} | trace]}
    else
      {:impasse, impasse(:tie, attribute, :multiple, survivors, :no_separating_preference),
       trace}
    end
  end

  defp mutually_indifferent?(prefs, survivors) do
    flat = items_with(prefs, :indifferent)
    numeric = numeric_values(prefs)

    pairs =
      for a <- survivors, b <- survivors, a != b, do: {a, b}

    Enum.all?(pairs, fn {a, b} ->
      (a in flat and b in flat) or
        (Map.has_key?(numeric, a) and Map.has_key?(numeric, b)) or
        pair_indifferent?(prefs, a, b)
    end)
  end

  defp pair_indifferent?(prefs, a, b) do
    Enum.any?(prefs, fn pref ->
      pref.type == :indifferent_pair and
        ((pref.item == a and pref.other == b) or (pref.item == b and pref.other == a))
    end)
  end

  defp select_indifferent(prefs, survivors, policy) do
    numeric = numeric_values(prefs)

    case policy do
      :random ->
        Enum.random(survivors)

      {:softmax, temperature} ->
        softmax_pick(survivors, numeric, temperature)

      _ ->
        highest_value(survivors, numeric)
    end
  end

  defp highest_value(survivors, numeric) do
    survivors
    |> Enum.with_index()
    |> Enum.max_by(fn {item, index} -> {Map.get(numeric, item, 0.0), -index} end)
    |> elem(0)
  end

  defp softmax_pick(survivors, numeric, temperature) do
    temp = if is_number(temperature) and temperature > 0.0, do: temperature * 1.0, else: 1.0
    valued = Enum.filter(survivors, fn item -> Map.has_key?(numeric, item) end)

    if valued == [] do
      highest_value(survivors, numeric)
    else
      # Shift by the max value before exponentiating so a large score cannot
      # overflow to infinity; this does not change the resulting distribution.
      shift =
        valued
        |> Enum.map(fn item -> Map.get(numeric, item, 0.0) end)
        |> Enum.max(fn -> 0.0 end)

      weights =
        Enum.map(valued, fn item ->
          {item, :math.exp((Map.get(numeric, item, 0.0) - shift) / temp)}
        end)

      total = Enum.reduce(weights, 0.0, fn {_item, w}, acc -> acc + w end)
      draw = :rand.uniform() * total

      weights
      |> Enum.reduce_while({nil, 0.0}, fn {item, w}, {_last, acc} ->
        acc2 = acc + w
        if acc2 >= draw, do: {:halt, {item, acc2}}, else: {:cont, {item, acc2}}
      end)
      |> elem(0)
      |> then(fn
        nil -> highest_value(valued, numeric)
        item -> item
      end)
    end
  end

  # ── Construction helpers ───────────────────────────────────────────────────

  @doc "Build an `:acceptable` preference."
  @spec acceptable(item(), term()) :: pref()
  def acceptable(item, source \\ nil), do: unary(:acceptable, item, source)

  @doc "Build a `:reject` preference."
  @spec reject(item(), term()) :: pref()
  def reject(item, source \\ nil), do: unary(:reject, item, source)

  @doc "Build a `:require` preference. Overrides everything short of a conflict."
  @spec require_item(item(), term()) :: pref()
  def require_item(item, source \\ nil), do: unary(:require, item, source)

  @doc "Build a `:prohibit` preference."
  @spec prohibit(item(), term()) :: pref()
  def prohibit(item, source \\ nil), do: unary(:prohibit, item, source)

  @doc "Build a `:best` preference."
  @spec best(item(), term()) :: pref()
  def best(item, source \\ nil), do: unary(:best, item, source)

  @doc "Build a `:worst` preference."
  @spec worst(item(), term()) :: pref()
  def worst(item, source \\ nil), do: unary(:worst, item, source)

  @doc "Build a unary `:indifferent` preference."
  @spec indifferent(item(), term()) :: pref()
  def indifferent(item, source \\ nil), do: unary(:indifferent, item, source)

  @doc "Build a `:better` preference: `item` beats `other`."
  @spec better(item(), item(), term()) :: pref()
  def better(item, other, source \\ nil),
    do: %{type: :better, item: item, other: other, value: nil, source: source}

  @doc "Build a `:worse` preference: `item` loses to `other`."
  @spec worse(item(), item(), term()) :: pref()
  def worse(item, other, source \\ nil),
    do: %{type: :worse, item: item, other: other, value: nil, source: source}

  @doc "Build a numeric indifferent preference carrying a scalar value."
  @spec numeric(item(), number(), term()) :: pref()
  def numeric(item, value, source \\ nil) when is_number(value),
    do: %{type: :numeric_indifferent, item: item, other: nil, value: value * 1.0, source: source}

  @doc """
  Bridge Symbrella's existing numeric slates into preference form.

  Each entry may be `{id, score}` or a map carrying `:id`/`:score`. Every
  candidate becomes `:acceptable` plus `:numeric_indifferent`, which reproduces
  current highest-score behavior exactly while making the slate expressible in
  preference terms. Symbolic preferences can then be layered on top by callers
  such as `Brain.LIFG` or `Brain.ActionSelector` without changing this baseline.
  """
  @spec from_scores([{item(), number()} | map()], term()) :: [pref()]
  def from_scores(scored, source \\ :numeric_slate) when is_list(scored) do
    scored
    |> Enum.flat_map(fn entry ->
      case score_entry(entry) do
        {:ok, id, score} -> [acceptable(id, source), numeric(id, score, source)]
        :error -> []
      end
    end)
  end

  defp score_entry({id, score}) when is_number(score), do: {:ok, id, score}

  defp score_entry(%{} = entry) do
    id = Map.get(entry, :id, Map.get(entry, "id"))
    score = Map.get(entry, :score, Map.get(entry, "score"))

    cond do
      is_nil(id) -> :error
      is_number(score) -> {:ok, id, score}
      true -> {:ok, id, 0.0}
    end
  end

  defp score_entry(_), do: :error

  # ── Internals ──────────────────────────────────────────────────────────────

  defp unary(type, item, source),
    do: %{type: type, item: item, other: nil, value: nil, source: source}

  defp valid?(%{type: type, item: _item}) when type in @unary, do: true

  defp valid?(%{type: type, item: _item, other: other}) when type in @binary,
    do: not is_nil(other)

  defp valid?(%{type: :numeric_indifferent, item: _item, value: value}), do: is_number(value)
  defp valid?(_), do: false

  defp normalize(%{} = pref) do
    %{
      type: pref.type,
      item: pref.item,
      other: Map.get(pref, :other),
      value: Map.get(pref, :value),
      source: Map.get(pref, :source)
    }
  end

  # An acceptable, a require, or any preference that mentions an item as a
  # viable choice puts it on the slate. Soar requires an explicit acceptable;
  # we also admit `:require` because a require implies acceptability.
  defp acceptable_items(prefs) do
    prefs
    |> Enum.flat_map(fn pref ->
      case pref.type do
        :acceptable -> [pref.item]
        :require -> [pref.item]
        _ -> []
      end
    end)
    |> Enum.uniq()
  end

  defp items_with(prefs, type) do
    prefs
    |> Enum.filter(fn pref -> pref.type == type end)
    |> Enum.map(fn pref -> pref.item end)
    |> Enum.uniq()
  end

  defp numeric_values(prefs) do
    prefs
    |> Enum.filter(fn pref -> pref.type == :numeric_indifferent end)
    |> Enum.reduce(%{}, fn pref, acc ->
      Map.update(acc, pref.item, pref.value, fn existing -> max(existing, pref.value) end)
    end)
  end

  defp impasse(type, attribute, choices, items, reason) do
    %{
      type: type,
      attribute: attribute,
      choices: choices,
      items: items,
      item_count: length(items),
      reason: reason
    }
  end

  defp attribute_opt(:state), do: :state
  defp attribute_opt(_), do: :operator
end
