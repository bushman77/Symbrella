defmodule Brain.GoalStack do
  @moduledoc """
  Bounded runtime goal stack for self-regulation, with Soar-style substates.

  Goals are intentionally small maps. The stack is inspectable, priority ordered,
  and safe to restore from persisted self-continuity snapshots.

  ## Substates (P-070)

  Before P-070 this was a flat, priority-ordered *set*: pushing two goals gave
  two peers competing on `priority`, with no record of which goal existed in
  order to serve another. That is enough for self-regulation goals such as
  `reduce uncertainty`, but it cannot represent impasse-driven subgoaling, where
  the defining property is hierarchy — a substate is created *because* a
  decision in its superstate could not be made, and resolving it hands a result
  back up.

  SoarSuite 9.6.5 models this with `^superstate` on every substate and
  productions that read `^superstate.operator.name` to know why they exist
  (`Agents/default/simple.soar`). This module adds the same three things:

    * `:parent_id` — the goal this one was created to serve (Soar `^superstate`)
    * `:depth` — distance from the root goal, bounded by `:max_depth`
    * `:result` / `:results` — what a substate returned, recorded on its parent
      (bounded to the last 8; `Brain.SelfContinuity` serializes these through
      `json_safe/1`, so a tuple result survives a snapshot as a list — results
      are inspectable provenance, not load-bearing state)

  Ordering is unchanged: `active_goals/1` still sorts by priority then tension,
  so existing callers and dashboards see what they saw before. The hierarchy is
  read through `stack/0`, `current/0` and `children/1`.

  ## Why the depth bound matters

  Soar can subgoal indefinitely: an impasse inside a substate creates another
  substate, and a mis-specified resolver recurses until the agent is doing
  nothing but deliberating about deliberating. `:max_depth` (default `8`)
  makes that failure loud and bounded rather than silent, which is the same
  reason Soar's default productions give up on a substate once `^quiescence t`
  appears.

  Pushing a substate does not gate Working Memory, select an operator, or learn
  anything. `Brain.BasalGanglia` remains the canonical admission authority.
  """

  use GenServer

  alias Brain.Impasse

  @name __MODULE__
  @default_keep 12
  @default_max_depth 8
  @max_results 8

  @type goal :: %{
          id: binary(),
          label: binary(),
          priority: float(),
          tension: float(),
          source: atom() | binary(),
          reason: atom() | binary() | nil,
          status: :active,
          parent_id: binary() | nil,
          depth: non_neg_integer(),
          impasse_type: Impasse.impasse_type() | nil,
          results: [term()],
          inserted_at_ms: integer(),
          updated_at_ms: integer()
        }

  @spec start_link(keyword()) :: GenServer.on_start()
  def start_link(opts \\ []) do
    GenServer.start_link(__MODULE__, opts, name: @name)
  end

  @spec push(map() | keyword()) :: {:ok, goal()} | {:error, term()}
  def push(goal) when is_map(goal) or is_list(goal) do
    call_if_running({:push, Map.new(goal)})
  end

  @spec complete(binary(), atom() | binary()) :: :ok | {:error, term()}
  def complete(id, reason \\ :completed) when is_binary(id) do
    call_if_running({:complete, id, reason})
  end

  @doc """
  Push a goal as a substate of `parent_id` (Soar's `^superstate` link).

  Fails with `{:error, :unknown_parent}` if the parent is not active and with
  `{:error, :max_depth_exceeded}` at the depth bound, so runaway subgoaling
  stops instead of quietly consuming the stack.
  """
  @spec push_substate(binary(), map() | keyword()) :: {:ok, goal()} | {:error, term()}
  def push_substate(parent_id, goal) when is_binary(parent_id) and (is_map(goal) or is_list(goal)) do
    call_if_running({:push_substate, parent_id, Map.new(goal)})
  end

  @doc """
  Push a substate derived from a `Brain.Impasse`.

  The substate carries the impasse type and is labelled the way Soar labels it
  (`selection` for a tie or conflict, `operator-no-change`, and so on), so the
  stack reads as a record of *why* she is stuck rather than just *that* she is.
  Priority and tension default to the impasse's urgency; pass `:priority` or
  `:tension` in `attrs` to override.
  """
  @spec push_impasse(binary(), Impasse.t(), map() | keyword()) :: {:ok, goal()} | {:error, term()}
  def push_impasse(parent_id, impasse, attrs \\ %{})

  def push_impasse(parent_id, %Impasse{} = impasse, attrs)
      when is_binary(parent_id) and (is_map(attrs) or is_list(attrs)) do
    base = %{
      id: impasse.id,
      label: Impasse.substate_label(impasse),
      priority: impasse_priority(impasse),
      tension: impasse_tension(impasse),
      source: impasse.source,
      reason: impasse.reason,
      impasse_type: impasse.type
    }

    push_substate(parent_id, Map.merge(base, Map.new(attrs)))
  end

  @doc """
  Complete a substate and return `result` to its parent.

  The result is appended to the parent's bounded `:results` list. Soar creates
  results by having substate productions write into the superstate; recording
  them on the parent keeps that provenance inspectable without giving a substate
  a write path into Working Memory.
  """
  @spec resolve(binary(), term(), atom() | binary()) :: :ok | {:error, term()}
  def resolve(id, result, reason \\ :resolved) when is_binary(id) do
    call_if_running({:resolve, id, result, reason})
  end

  @doc "Active goals whose `:parent_id` is `id`."
  @spec children(binary()) :: [goal()]
  def children(id) when is_binary(id) do
    case call_if_running({:children, id}) do
      {:ok, goals} -> goals
      _ -> []
    end
  end

  @doc """
  The active substate chain, ordered shallowest first.

  This is the Soar state stack: the root goal, then the substate it impassed
  into, and so on. Where several chains are active the highest-priority root
  wins, matching `active_goals/1`'s ordering.
  """
  @spec stack() :: [goal()]
  def stack do
    case call_if_running(:stack) do
      {:ok, goals} -> goals
      _ -> []
    end
  end

  @doc "The deepest active substate — what Soar would call the current state."
  @spec current() :: goal() | nil
  def current, do: List.last(stack())

  @spec reduce_uncertainty(map() | struct()) :: :ok | {:error, term()}
  def reduce_uncertainty(self_model) when is_map(self_model) do
    uncertainty = number(map_get(self_model, :uncertainty, 0.0))

    if uncertainty >= 0.65 do
      goal = %{
        id: "self|goal|reduce_uncertainty",
        label: "reduce uncertainty",
        priority: clamp01(0.35 + uncertainty * 0.65),
        tension: uncertainty,
        source: :self_model,
        reason: :high_uncertainty
      }

      case push(goal) do
        {:ok, _goal} -> :ok
        other -> other
      end
    else
      complete("self|goal|reduce_uncertainty", :uncertainty_reduced)
    end
  end

  @spec restore_active([map()]) :: :ok | {:error, term()}
  def restore_active(goals) when is_list(goals) do
    call_if_running({:restore_active, goals})
  end

  @spec active_goals(pos_integer()) :: [goal()]
  def active_goals(limit \\ 5) when is_integer(limit) and limit > 0 do
    case call_if_running({:active_goals, limit}) do
      {:ok, goals} -> goals
      _ -> []
    end
  end

  @spec status() :: {:ok, map()} | {:error, term()}
  def status, do: call_if_running(:status)

  @spec reset() :: :ok | {:error, term()}
  def reset, do: call_if_running(:reset)

  @impl true
  def init(opts) do
    keep =
      opts
      |> Keyword.get(:keep, @default_keep)
      |> normalize_keep()

    max_depth =
      opts
      |> Keyword.get(:max_depth, @default_max_depth)
      |> normalize_max_depth()

    {:ok, %{keep: keep, max_depth: max_depth, goals: []}}
  end

  @impl true
  def handle_call({:push, raw_goal}, _from, state) do
    goal = normalize_goal(raw_goal)
    goals = upsert_goal(state.goals, goal, state.keep)

    emit(:updated, %{active_count: length(goals)}, %{reason: goal.reason, top_goal: goal.id})

    {:reply, {:ok, goal}, %{state | goals: goals}}
  end

  def handle_call({:push_substate, parent_id, raw_goal}, _from, state) do
    case Enum.find(state.goals, fn goal -> goal.id == parent_id end) do
      nil ->
        {:reply, {:error, :unknown_parent}, state}

      parent ->
        depth = parent.depth + 1

        if depth > state.max_depth do
          emit(:depth_exceeded, %{active_count: length(state.goals), depth: depth}, %{
            reason: :max_depth_exceeded,
            top_goal: parent_id
          })

          {:reply, {:error, :max_depth_exceeded}, state}
        else
          goal =
            raw_goal
            |> Map.put(:parent_id, parent_id)
            |> Map.put(:depth, depth)
            |> normalize_goal()

          goals = upsert_goal(state.goals, goal, state.keep)

          emit(:substate_pushed, %{active_count: length(goals), depth: depth}, %{
            reason: goal.reason,
            top_goal: goal.id,
            parent_goal: parent_id,
            impasse_type: goal.impasse_type
          })

          {:reply, {:ok, goal}, %{state | goals: goals}}
        end
    end
  end

  def handle_call({:complete, id, reason}, _from, state) do
    {removed, goals} = remove_goal(state.goals, id)

    if removed do
      emit(:updated, %{active_count: length(goals)}, %{reason: reason, completed_goal: id})
    end

    {:reply, :ok, %{state | goals: goals}}
  end

  def handle_call({:resolve, id, result, reason}, _from, state) do
    case Enum.find(state.goals, fn goal -> goal.id == id end) do
      nil ->
        {:reply, {:error, :unknown_goal}, state}

      goal ->
        {_removed, goals} = remove_goal(state.goals, id)
        goals = record_result(goals, goal.parent_id, result)

        emit(:resolved, %{active_count: length(goals), depth: goal.depth}, %{
          reason: reason,
          completed_goal: id,
          parent_goal: goal.parent_id,
          impasse_type: goal.impasse_type
        })

        {:reply, :ok, %{state | goals: goals}}
    end
  end

  def handle_call({:children, id}, _from, state) do
    {:reply, {:ok, Enum.filter(state.goals, fn goal -> goal.parent_id == id end)}, state}
  end

  def handle_call(:stack, _from, state) do
    {:reply, {:ok, build_stack(state.goals)}, state}
  end

  def handle_call({:restore_active, raw_goals}, _from, state) do
    goals =
      raw_goals
      |> Enum.filter(&is_map/1)
      |> Enum.map(&normalize_goal/1)
      |> order_goals()
      |> Enum.take(state.keep)

    emit(:restored, %{active_count: length(goals)}, %{count: length(goals)})

    {:reply, :ok, %{state | goals: goals}}
  end

  def handle_call({:active_goals, limit}, _from, state) do
    {:reply, {:ok, Enum.take(state.goals, limit)}, state}
  end

  def handle_call(:status, _from, state) do
    stack = build_stack(state.goals)

    {:reply,
     {:ok,
      %{
        active_count: length(state.goals),
        keep: state.keep,
        max_depth: state.max_depth,
        depth: length(stack),
        current_goal: stack |> List.last() |> goal_id(),
        goals: state.goals
      }}, state}
  end

  def handle_call(:reset, _from, state) do
    {:reply, :ok, %{state | goals: []}}
  end

  defp call_if_running(message) do
    case Process.whereis(@name) do
      nil -> {:error, :not_running}
      pid -> GenServer.call(pid, message)
    end
  end

  defp normalize_goal(raw_goal) do
    now = System.system_time(:millisecond)

    id =
      raw_goal |> map_get(:id, "self|goal|#{System.unique_integer([:positive])}") |> to_string()

    label = raw_goal |> map_get(:label, id) |> to_string()
    parent_id = normalize_parent(map_get(raw_goal, :parent_id, nil))

    %{
      id: id,
      label: label,
      priority: raw_goal |> map_get(:priority, 0.5) |> number() |> clamp01(),
      tension: raw_goal |> map_get(:tension, 0.5) |> number() |> clamp01(),
      source: map_get(raw_goal, :source, :runtime),
      reason: map_get(raw_goal, :reason, nil),
      status: :active,
      parent_id: parent_id,
      depth: raw_goal |> map_get(:depth, 0) |> normalize_depth(),
      impasse_type: normalize_impasse_type(map_get(raw_goal, :impasse_type, nil)),
      results: raw_goal |> map_get(:results, []) |> normalize_results(),
      inserted_at_ms: map_get(raw_goal, :inserted_at_ms, now),
      updated_at_ms: now
    }
  end

  # Re-pushing an existing id keeps whatever results its substates already
  # returned; a goal should not lose its history by being re-prioritized.
  defp upsert_goal(goals, goal, keep) do
    existing = Enum.find(goals, fn candidate -> candidate.id == goal.id end)

    goal =
      case existing do
        nil -> goal
        %{results: []} -> goal
        %{results: results} -> %{goal | results: merge_results(results, goal.results)}
      end

    goals
    |> Enum.reject(fn candidate -> candidate.id == goal.id end)
    |> then(fn rest -> [goal | rest] end)
    |> order_goals()
    |> Enum.take(keep)
  end

  # Completing a goal orphans any substate created to serve it, so those are
  # dropped with it rather than left pointing at a parent that no longer exists.
  defp remove_goal(goals, id) do
    doomed = descendant_ids(goals, [id])
    goals2 = Enum.reject(goals, fn goal -> goal.id in doomed end)
    {length(goals2) != length(goals), goals2}
  end

  defp descendant_ids(goals, ids) do
    children =
      goals
      |> Enum.filter(fn goal -> goal.parent_id in ids end)
      |> Enum.map(fn goal -> goal.id end)
      |> Enum.reject(fn child_id -> child_id in ids end)

    case children do
      [] -> ids
      _ -> descendant_ids(goals, ids ++ children)
    end
  end

  defp record_result(goals, nil, _result), do: goals

  defp record_result(goals, parent_id, result) do
    Enum.map(goals, fn goal ->
      if goal.id == parent_id do
        %{goal | results: merge_results(goal.results, [result]), updated_at_ms: System.system_time(:millisecond)}
      else
        goal
      end
    end)
  end

  defp merge_results(existing, added) do
    (existing ++ added) |> Enum.take(-@max_results)
  end

  # Walk down from the highest-priority root through its substates. Where a
  # goal has several substates the highest-priority one continues the chain.
  defp build_stack(goals) do
    roots = Enum.filter(goals, fn goal -> is_nil(goal.parent_id) end)

    case roots do
      [] -> []
      _ -> descend(goals, List.first(order_goals(roots)), [])
    end
  end

  defp descend(goals, goal, acc), do: descend(goals, goal, acc, [])

  defp descend(_goals, nil, acc, _seen), do: Enum.reverse(acc)

  defp descend(goals, goal, acc, seen) do
    # A restored snapshot is persisted data and could carry a parent_id loop;
    # walking it naively would hang this GenServer, so stop on a repeat.
    if goal.id in seen do
      Enum.reverse(acc)
    else
      next =
        goals
        |> Enum.filter(fn candidate -> candidate.parent_id == goal.id end)
        |> order_goals()
        |> List.first()

      descend(goals, next, [goal | acc], [goal.id | seen])
    end
  end

  defp goal_id(nil), do: nil
  defp goal_id(%{id: id}), do: id

  defp order_goals(goals) do
    Enum.sort_by(goals, &{&1.priority, &1.tension, &1.updated_at_ms}, :desc)
  end

  defp impasse_priority(%Impasse{type: :constraint_failure}), do: 0.9
  defp impasse_priority(%Impasse{type: :conflict}), do: 0.8
  defp impasse_priority(%Impasse{type: :no_change}), do: 0.7
  defp impasse_priority(%Impasse{}), do: 0.6

  defp impasse_tension(%Impasse{item_count: count}) when count > 1, do: 0.7
  defp impasse_tension(%Impasse{}), do: 0.5

  defp normalize_keep(keep) when is_integer(keep) and keep > 0, do: keep
  defp normalize_keep(_), do: @default_keep

  defp normalize_max_depth(depth) when is_integer(depth) and depth > 0, do: depth
  defp normalize_max_depth(_), do: @default_max_depth

  defp normalize_depth(depth) when is_integer(depth) and depth >= 0, do: depth
  defp normalize_depth(_), do: 0

  defp normalize_parent(nil), do: nil
  defp normalize_parent(parent_id) when is_binary(parent_id), do: parent_id
  defp normalize_parent(_), do: nil

  defp normalize_impasse_type(type)
       when type in [:tie, :conflict, :constraint_failure, :no_change],
       do: type

  # Snapshots round-trip through JSON, so accept the closed set of known names
  # as strings rather than calling String.to_atom/1 on persisted data.
  defp normalize_impasse_type("tie"), do: :tie
  defp normalize_impasse_type("conflict"), do: :conflict
  defp normalize_impasse_type("constraint_failure"), do: :constraint_failure
  defp normalize_impasse_type("no_change"), do: :no_change
  defp normalize_impasse_type(_), do: nil

  defp normalize_results(results) when is_list(results), do: Enum.take(results, -@max_results)
  defp normalize_results(_), do: []

  defp emit(decision, measurements, metadata) do
    :telemetry.execute(
      [:brain, :goal_stack, :update],
      Map.put(measurements, :count, 1),
      Map.put(metadata, :decision, decision)
    )
  end

  defp map_get(map, key, default) when is_map(map) and is_atom(key) do
    Map.get(map, key, Map.get(map, Atom.to_string(key), default))
  end

  defp number(value) when is_integer(value), do: value * 1.0
  defp number(value) when is_float(value), do: value
  defp number(_), do: 0.0

  defp clamp01(value) when is_number(value), do: value |> max(0.0) |> min(1.0)
  defp clamp01(_), do: 0.0
end
