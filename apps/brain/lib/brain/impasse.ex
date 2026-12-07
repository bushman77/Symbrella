# apps/brain/lib/brain/impasse.ex
defmodule Brain.Impasse do
  @moduledoc """
  Typed impasse — a first-class record of *how* a decision failed (P-069).

  Ported from the substate structure SoarSuite 9.6.5 creates when the decision
  procedure cannot select an operator. In Soar the architecture augments the new
  substate with `^impasse`, `^attribute`, `^choices`, `^item`, `^item-count` and
  (at quiescence) `^quiescence t`; the default productions in
  `Agents/default/simple.soar` then branch on exactly those values. This struct
  carries the same fields so Symbrella can branch the same way.

  ## The taxonomy

  Soar's four impasse types, with the `attribute`/`choices` pairs the agent
  corpus actually uses:

  | type                 | attribute   | choices              | meaning                                  |
  |----------------------|-------------|----------------------|------------------------------------------|
  | `:tie`               | `:operator` | `:multiple`          | equally supported, nothing separates them |
  | `:conflict`          | `:operator` | `:multiple`          | preferences contradict each other         |
  | `:constraint_failure`| `:operator` | `:constraint_failure`| a hard constraint cannot be satisfied     |
  | `:no_change`         | `:operator` | `:none`              | nothing proposed for the decision         |
  | `:no_change`         | `:state`    | `:none`              | nothing to do in this state at all        |

  The distinction is the whole point. Symbrella can already detect *that* a
  decision is unresolved — `Brain.LIFG.CompetitionMetrics` reports margin,
  entropy and tie sets, `Brain.ACC` reports conflict, and
  `Core.Curiosity.ComprehensionGaps` reports unresolved terms — but each
  detector has its own bespoke response and none of them says which *kind* of
  stuck this is. A tie wants more evidence between known options; a no-change
  wants a new option; a constraint failure wants a relaxed constraint or a
  refusal. Routing all three into the same fallback is why unfamiliar sentences
  degrade in the same undifferentiated way.

  ## What this module does not do

  P-069 is telemetry-only. Building an impasse emits
  `[:brain, :impasse, :detected]` and nothing else: no substate is pushed, no
  Working Memory is written, no candidate is eliminated, no learning occurs, and
  `Brain.BasalGanglia` remains the canonical admission gate. `resolver/1`
  reports which subsystem *would* own each type; nothing in this module calls it.
  Substate creation lands separately in `Brain.GoalStack` (P-070), and actually
  routing to resolvers is deferred to P-071.
  """

  alias Brain.LIFG.CompetitionMetrics

  @type impasse_type :: :tie | :conflict | :constraint_failure | :no_change
  @type attribute :: :operator | :state
  @type choices :: :multiple | :none | :constraint_failure

  @type t :: %__MODULE__{
          id: binary(),
          type: impasse_type(),
          attribute: attribute(),
          choices: choices(),
          items: [term()],
          item_count: non_neg_integer(),
          quiescence: boolean(),
          reason: atom(),
          source: atom(),
          detail: map(),
          at_ms: integer()
        }

  defstruct id: nil,
            type: :no_change,
            attribute: :operator,
            choices: :none,
            items: [],
            item_count: 0,
            quiescence: false,
            reason: :unspecified,
            source: :unknown,
            detail: %{},
            at_ms: 0

  @types [:tie, :conflict, :constraint_failure, :no_change]

  # Mirrors P-060's existing uncertainty triggers so an impasse derived from
  # Stage1 metrics fires on the same evidence the predicate competition already
  # uses, rather than introducing a second, divergent threshold.
  @default_entropy_threshold 0.95
  @default_relative_margin_threshold 0.10

  @doc """
  Build a normalized impasse.

  Unknown types normalize to `:no_change`; `choices` and `attribute` are forced
  into the Soar-legal pairs so a malformed caller cannot invent a fifth impasse.
  """
  @spec new(map() | keyword()) :: t()
  def new(fields) when is_map(fields) or is_list(fields) do
    map = Map.new(fields)

    type = normalize_type(Map.get(map, :type))
    attribute = normalize_attribute(Map.get(map, :attribute))
    items = normalize_items(Map.get(map, :items, []))
    choices = normalize_choices(Map.get(map, :choices), type, items)

    %__MODULE__{
      id: Map.get(map, :id) || generate_id(type),
      type: type,
      attribute: attribute,
      choices: choices,
      items: items,
      item_count: length(items),
      quiescence: Map.get(map, :quiescence, false) == true,
      reason: atomize(Map.get(map, :reason, :unspecified)),
      source: atomize(Map.get(map, :source, :unknown)),
      detail: normalize_detail(Map.get(map, :detail, %{})),
      at_ms: Map.get(map, :at_ms) || System.system_time(:millisecond)
    }
  end

  @doc """
  Build an impasse from a `Brain.Preferences.resolve/2` impasse map.

  This is the principled path: the type comes out of the preference lattice
  rather than a threshold, so `:conflict` and `:constraint_failure` are
  reachable at all.
  """
  @spec from_preferences(map(), keyword()) :: t()
  def from_preferences(%{type: _type} = impasse, opts \\ []) do
    impasse
    |> Map.take([:type, :attribute, :choices, :items, :reason])
    |> Map.put(:source, Keyword.get(opts, :source, :preferences))
    |> Map.put(:detail, Map.new(Keyword.get(opts, :detail, [])))
    |> Map.put(:quiescence, Keyword.get(opts, :quiescence, false))
    |> new()
  end

  @doc """
  Derive a `:tie` impasse from P-059 Stage1 competition metrics.

  Returns `{:ok, impasse}` when the measured distribution is unresolved, and
  `:none` otherwise. A numeric slate can only ever produce `:tie` or
  `:no_change` — it has no way to express contradiction — which is precisely the
  gap `Brain.Preferences` fills.

  ## Options

    * `:entropy_threshold` — default `#{@default_entropy_threshold}`
    * `:relative_margin_threshold` — default `#{@default_relative_margin_threshold}`
    * `:quiescence` — mark that no further elaboration is expected
  """
  @spec from_competition_metrics(map(), keyword()) :: {:ok, t()} | :none
  def from_competition_metrics(metrics, opts \\ [])

  def from_competition_metrics(%{source: :stage1_uncapped_softmax} = metrics, opts) do
    entropy_threshold = Keyword.get(opts, :entropy_threshold, @default_entropy_threshold)
    margin_threshold = Keyword.get(opts, :relative_margin_threshold, @default_relative_margin_threshold)

    status = Map.get(metrics, :status)
    entropy = Map.get(metrics, :normalized_entropy)
    relative_margin = Map.get(metrics, :relative_margin)
    tied_ids = Map.get(metrics, :tied_candidate_ids, [])

    tied? = status == :tied
    high_entropy? = is_number(entropy) and entropy >= entropy_threshold
    thin_margin? = is_number(relative_margin) and relative_margin <= margin_threshold
    unresolved_singleton? = status == :pruned_singleton

    cond do
      tied? or high_entropy? or thin_margin? ->
        items =
          case tied_ids do
            [] -> List.wrap(Map.get(metrics, :top_id))
            ids -> ids
          end

        {:ok,
         new(%{
           type: :tie,
           attribute: :operator,
           choices: :multiple,
           items: items,
           reason: tie_reason(tied?, high_entropy?, thin_margin?),
           source: :lifg_competition,
           quiescence: Keyword.get(opts, :quiescence, false),
           detail: %{
             status: status,
             candidate_count: Map.get(metrics, :candidate_count),
             normalized_entropy: entropy,
             relative_margin: relative_margin,
             absolute_margin: Map.get(metrics, :absolute_margin),
             tied_count: Map.get(metrics, :tied_count),
             tied_ids_truncated?: Map.get(metrics, :tied_ids_truncated?, false),
             score_kind: Map.get(metrics, :score_kind),
             structurally_pruned?: Map.get(metrics, :structurally_pruned?, false)
           }
         })}

      unresolved_singleton? ->
        {:ok,
         new(%{
           type: :no_change,
           attribute: :operator,
           choices: :none,
           items: List.wrap(Map.get(metrics, :top_id)),
           reason: :pruned_singleton_unresolved,
           source: :lifg_competition,
           quiescence: Keyword.get(opts, :quiescence, false),
           detail: %{status: status, structurally_pruned?: true}
         })}

      true ->
        :none
    end
  end

  def from_competition_metrics(_metrics, _opts), do: :none

  @doc """
  Measure a Stage1 distribution and derive an impasse in one step.

  Convenience wrapper over `Brain.LIFG.CompetitionMetrics.measure/2`; the
  metrics themselves are unchanged and still available to the caller.
  """
  @spec from_rows([{binary(), number()}], keyword()) :: {:ok, t(), map()} | {:none, map()}
  def from_rows(rows, opts \\ []) when is_list(rows) do
    metrics = CompetitionMetrics.measure(rows, opts)

    case from_competition_metrics(metrics, opts) do
      {:ok, impasse} -> {:ok, impasse, metrics}
      :none -> {:none, metrics}
    end
  end

  @doc """
  Soar-style label for the substate an impasse would create.

  Soar names any `^choices multiple` substate `selection` and evaluates its
  items with `evaluate-operator`; a no-change substate is named after the
  superoperator. These labels keep `Brain.GoalStack` entries legible in the
  dashboard without inventing new vocabulary.
  """
  @spec substate_label(t()) :: binary()
  def substate_label(%__MODULE__{choices: :multiple}), do: "selection"
  def substate_label(%__MODULE__{choices: :constraint_failure}), do: "constraint-failure"
  def substate_label(%__MODULE__{attribute: :state}), do: "state-no-change"
  def substate_label(%__MODULE__{}), do: "operator-no-change"

  @doc """
  Advisory map from impasse type to the Symbrella subsystem that already owns
  that kind of repair. Documentation-as-code for P-071; nothing dispatches on it
  yet.

    * `:tie` — more evidence between known options
      (`Brain.LIFG.Reanalysis`, predicate competition)
    * `:conflict` — contradictory evidence needs revision
      (`Core.Response.EvidenceRevision`)
    * `:constraint_failure` — a gate refused; surface it, do not retry blindly
      (`Brain.LIFG.BoundaryGuard`, `Brain.ActionSelector` safety gate)
    * `:no_change` / `:operator` — no option exists; acquire one
      (`Core.Curiosity.EvidenceAcquisition`)
    * `:no_change` / `:state` — nothing to work with; ask the user
      (`Core.Curiosity.ClarificationLoop`)
  """
  @spec resolver(t()) :: atom()
  def resolver(%__MODULE__{type: :tie}), do: :evaluate_candidates
  def resolver(%__MODULE__{type: :conflict}), do: :revise_evidence
  def resolver(%__MODULE__{type: :constraint_failure}), do: :surface_constraint
  def resolver(%__MODULE__{type: :no_change, attribute: :state}), do: :request_clarification
  def resolver(%__MODULE__{type: :no_change}), do: :acquire_evidence

  @doc "True when the term is a normalized impasse."
  @spec impasse?(term()) :: boolean()
  def impasse?(%__MODULE__{}), do: true
  def impasse?(_), do: false

  @doc """
  Mark an impasse as having reached quiescence without resolving.

  Soar's default productions treat `^quiescence t` as licence to give up on a
  substate — that is how `default*select*indifferent-and-worst*tied` breaks an
  unresolvable tie and how `default*select*reject*conflict` abandons an
  unresolvable conflict. Symbrella needs the same signal to avoid re-entering a
  subgoal it has already exhausted.
  """
  @spec quiesce(t()) :: t()
  def quiesce(%__MODULE__{} = impasse), do: %{impasse | quiescence: true}

  @doc """
  Emit `[:brain, :impasse, :detected]` and return the impasse unchanged.

  Measurements: `%{count: 1, item_count: n}` plus any numeric detail.
  Metadata: type, attribute, choices, reason, source, resolver, quiescence,
  bounded item list, and `v: 1`.
  """
  @spec emit(t()) :: t()
  def emit(%__MODULE__{} = impasse) do
    :telemetry.execute(
      [:brain, :impasse, :detected],
      %{count: 1, item_count: impasse.item_count},
      %{
        id: impasse.id,
        type: impasse.type,
        attribute: impasse.attribute,
        choices: impasse.choices,
        reason: impasse.reason,
        source: impasse.source,
        resolver: resolver(impasse),
        quiescence: impasse.quiescence,
        substate_label: substate_label(impasse),
        items: Enum.take(impasse.items, 16),
        detail: impasse.detail,
        v: 1
      }
    )

    impasse
  end

  @doc "Compact, dashboard-safe summary."
  @spec summary(t()) :: map()
  def summary(%__MODULE__{} = impasse) do
    %{
      id: impasse.id,
      type: impasse.type,
      attribute: impasse.attribute,
      choices: impasse.choices,
      item_count: impasse.item_count,
      items: Enum.take(impasse.items, 8),
      reason: impasse.reason,
      source: impasse.source,
      resolver: resolver(impasse),
      quiescence: impasse.quiescence,
      label: substate_label(impasse)
    }
  end

  # ── Internals ──────────────────────────────────────────────────────────────

  defp tie_reason(true, _entropy, _margin), do: :exact_tie
  defp tie_reason(false, true, _margin), do: :high_entropy
  defp tie_reason(false, false, true), do: :thin_margin
  defp tie_reason(_, _, _), do: :unresolved

  defp normalize_type(type) when type in @types, do: type
  defp normalize_type("tie"), do: :tie
  defp normalize_type("conflict"), do: :conflict
  defp normalize_type("constraint-failure"), do: :constraint_failure
  defp normalize_type("constraint_failure"), do: :constraint_failure
  defp normalize_type("no-change"), do: :no_change
  defp normalize_type("no_change"), do: :no_change
  defp normalize_type(_), do: :no_change

  defp normalize_attribute(:state), do: :state
  defp normalize_attribute("state"), do: :state
  defp normalize_attribute(_), do: :operator

  # Soar never pairs a type with an arbitrary `choices` value; keep the pairs legal.
  defp normalize_choices(_given, :constraint_failure, _items), do: :constraint_failure
  defp normalize_choices(_given, :tie, _items), do: :multiple
  defp normalize_choices(_given, :conflict, _items), do: :multiple
  defp normalize_choices(_given, :no_change, _items), do: :none

  defp normalize_items(items) when is_list(items), do: Enum.uniq(items)
  defp normalize_items(nil), do: []
  defp normalize_items(item), do: [item]

  defp normalize_detail(detail) when is_map(detail), do: detail
  defp normalize_detail(detail) when is_list(detail), do: Map.new(detail)
  defp normalize_detail(_), do: %{}

  defp atomize(value) when is_atom(value), do: value
  defp atomize(_), do: :unspecified

  defp generate_id(type) do
    "impasse|#{type}|#{System.unique_integer([:positive, :monotonic])}"
  end
end
