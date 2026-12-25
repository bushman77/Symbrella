defmodule Brain.GoalStackSubstateTest do
  use ExUnit.Case, async: false

  alias Brain.{GoalStack, Impasse}

  setup do
    case Process.whereis(GoalStack) do
      nil -> start_supervised!(GoalStack)
      _pid -> :ok
    end

    :ok = GoalStack.reset()
    :ok
  end

  defp root(id \\ "root", attrs \\ %{}) do
    {:ok, goal} =
      GoalStack.push(
        Map.merge(
          %{id: id, label: id, priority: 0.5, tension: 0.5},
          attrs
        )
      )

    goal
  end

  describe "push_substate/2" do
    test "links a substate to its parent and increments depth" do
      root()

      assert {:ok, substate} =
               GoalStack.push_substate("root", %{id: "sub", label: "resolve tie"})

      assert substate.parent_id == "root"
      assert substate.depth == 1
    end

    test "a root goal has no parent and depth zero" do
      goal = root()
      assert goal.parent_id == nil
      assert goal.depth == 0
    end

    test "depth accumulates down the chain" do
      root()
      {:ok, _} = GoalStack.push_substate("root", %{id: "a"})
      {:ok, b} = GoalStack.push_substate("a", %{id: "b"})
      {:ok, c} = GoalStack.push_substate("b", %{id: "c"})

      assert b.depth == 2
      assert c.depth == 3
    end

    test "an unknown parent is refused" do
      assert {:error, :unknown_parent} = GoalStack.push_substate("nope", %{id: "sub"})
    end

    test "runaway subgoaling stops at the depth bound" do
      # The supervised GoalStack is shared, so exercise the configured default
      # (8) rather than restarting the process with a smaller bound.
      assert {:ok, %{max_depth: max_depth}} = GoalStack.status()

      root()

      deepest =
        Enum.reduce(1..max_depth, "root", fn level, parent ->
          id = "d#{level}"
          assert {:ok, %{depth: ^level}} = GoalStack.push_substate(parent, %{id: id})
          id
        end)

      assert {:error, :max_depth_exceeded} =
               GoalStack.push_substate(deepest, %{id: "too-deep"})

      assert [] = GoalStack.children(deepest)
    end

    test "children/1 lists only direct substates" do
      root()
      {:ok, _} = GoalStack.push_substate("root", %{id: "a"})
      {:ok, _} = GoalStack.push_substate("root", %{id: "b"})
      {:ok, _} = GoalStack.push_substate("a", %{id: "a1"})

      assert ["a", "b"] = GoalStack.children("root") |> Enum.map(& &1.id) |> Enum.sort()
      assert ["a1"] = GoalStack.children("a") |> Enum.map(& &1.id)
      assert [] = GoalStack.children("b")
    end
  end

  describe "push_impasse/3" do
    test "labels and types the substate from the impasse" do
      root()

      impasse =
        Impasse.new(%{type: :tie, items: ["dog|noun|1", "dog|verb|1"], source: :lifg_competition})

      assert {:ok, substate} = GoalStack.push_impasse("root", impasse)

      assert substate.id == impasse.id
      assert substate.label == "selection"
      assert substate.impasse_type == :tie
      assert substate.parent_id == "root"
      assert substate.source == :lifg_competition
    end

    test "a constraint failure outranks a tie" do
      root()

      {:ok, tie} = GoalStack.push_impasse("root", Impasse.new(%{type: :tie, items: [:a, :b]}))

      {:ok, failure} =
        GoalStack.push_impasse("root", Impasse.new(%{type: :constraint_failure, items: [:a]}))

      assert failure.priority > tie.priority
    end

    test "explicit attributes override the derived priority" do
      root()

      assert {:ok, %{priority: 0.1}} =
               GoalStack.push_impasse("root", Impasse.new(%{type: :tie}), %{priority: 0.1})
    end

    test "a no_change state impasse is labelled as such" do
      root()

      impasse = Impasse.new(%{type: :no_change, attribute: :state})

      assert {:ok, %{label: "state-no-change", impasse_type: :no_change}} =
               GoalStack.push_impasse("root", impasse)
    end
  end

  describe "resolve/3" do
    test "returns a result to the parent and pops the substate" do
      root()
      {:ok, _} = GoalStack.push_substate("root", %{id: "sub"})

      assert :ok = GoalStack.resolve("sub", {:selected, "dog|noun|1"})

      assert [] = GoalStack.children("root")

      assert [%{id: "root", results: [{:selected, "dog|noun|1"}]}] =
               GoalStack.active_goals(5)
    end

    test "results accumulate on the parent in order" do
      root()
      {:ok, _} = GoalStack.push_substate("root", %{id: "s1"})
      {:ok, _} = GoalStack.push_substate("root", %{id: "s2"})

      :ok = GoalStack.resolve("s1", :first)
      :ok = GoalStack.resolve("s2", :second)

      assert [%{results: [:first, :second]}] = GoalStack.active_goals(5)
    end

    test "resolving a root goal drops it without error" do
      root()
      assert :ok = GoalStack.resolve("root", :done)
      assert [] = GoalStack.active_goals(5)
    end

    test "an unknown goal cannot be resolved" do
      assert {:error, :unknown_goal} = GoalStack.resolve("nope", :result)
    end

    test "re-pushing a parent does not discard results its substates returned" do
      root()
      {:ok, _} = GoalStack.push_substate("root", %{id: "sub"})
      :ok = GoalStack.resolve("sub", :kept)

      root("root", %{priority: 0.9})

      assert [%{id: "root", priority: 0.9, results: [:kept]}] = GoalStack.active_goals(5)
    end
  end

  describe "cascade completion" do
    test "completing a parent removes the substates created to serve it" do
      root()
      {:ok, _} = GoalStack.push_substate("root", %{id: "a"})
      {:ok, _} = GoalStack.push_substate("a", %{id: "a1"})
      {:ok, _} = GoalStack.push_substate("a1", %{id: "a2"})

      assert :ok = GoalStack.complete("root", :abandoned)
      assert [] = GoalStack.active_goals(5)
    end

    test "completing a mid-chain substate leaves the parent alone" do
      root()
      {:ok, _} = GoalStack.push_substate("root", %{id: "a"})
      {:ok, _} = GoalStack.push_substate("a", %{id: "a1"})

      assert :ok = GoalStack.complete("a", :abandoned)

      assert ["root"] = GoalStack.active_goals(5) |> Enum.map(& &1.id)
    end

    test "sibling chains are untouched" do
      root()
      {:ok, _} = GoalStack.push_substate("root", %{id: "a"})
      {:ok, _} = GoalStack.push_substate("root", %{id: "b"})
      {:ok, _} = GoalStack.push_substate("a", %{id: "a1"})

      assert :ok = GoalStack.complete("a", :abandoned)

      assert ["b", "root"] = GoalStack.active_goals(5) |> Enum.map(& &1.id) |> Enum.sort()
    end
  end

  describe "stack/0 and current/0" do
    test "the stack reads shallowest-first down the active chain" do
      root()
      {:ok, _} = GoalStack.push_substate("root", %{id: "a", priority: 0.4})
      {:ok, _} = GoalStack.push_substate("a", %{id: "a1", priority: 0.3})

      assert ["root", "a", "a1"] = GoalStack.stack() |> Enum.map(& &1.id)
      assert %{id: "a1"} = GoalStack.current()
    end

    test "the highest-priority substate continues the chain" do
      root()
      {:ok, _} = GoalStack.push_substate("root", %{id: "low", priority: 0.2})
      {:ok, _} = GoalStack.push_substate("root", %{id: "high", priority: 0.9})

      assert ["root", "high"] = GoalStack.stack() |> Enum.map(& &1.id)
      assert %{id: "high"} = GoalStack.current()
    end

    test "an empty stack has no current goal" do
      assert [] = GoalStack.stack()
      assert nil == GoalStack.current()
    end

    test "status reports depth and the current goal" do
      root()
      {:ok, _} = GoalStack.push_substate("root", %{id: "a"})

      assert {:ok, status} = GoalStack.status()
      assert status.depth == 2
      assert status.current_goal == "a"
      assert status.active_count == 2
    end
  end

  describe "backwards compatibility" do
    test "flat priority ordering is unchanged by the substate fields" do
      root("low", %{priority: 0.2, tension: 0.9})
      root("high", %{priority: 0.8, tension: 0.4})

      assert [%{id: "high"}, %{id: "low"}] = GoalStack.active_goals(2)
    end

    test "restore_active tolerates goals persisted without substate fields" do
      assert :ok =
               GoalStack.restore_active([
                 %{"id" => "legacy", "label" => "legacy goal", "priority" => 0.6}
               ])

      assert [%{id: "legacy", parent_id: nil, depth: 0, results: []}] =
               GoalStack.active_goals(5)
    end

    test "restore_active rebuilds a substate chain from string keys" do
      assert :ok =
               GoalStack.restore_active([
                 %{"id" => "r", "label" => "r", "priority" => 0.7},
                 %{
                   "id" => "s",
                   "label" => "selection",
                   "priority" => 0.6,
                   "parent_id" => "r",
                   "depth" => 1,
                   "impasse_type" => "tie"
                 }
               ])

      assert ["r", "s"] = GoalStack.stack() |> Enum.map(& &1.id)
      assert %{impasse_type: :tie} = GoalStack.current()
    end

    test "a parent_id cycle in restored data does not hang the stack" do
      assert :ok =
               GoalStack.restore_active([
                 %{"id" => "x", "label" => "x", "priority" => 0.7, "parent_id" => "y"},
                 %{"id" => "y", "label" => "y", "priority" => 0.6, "parent_id" => "x"}
               ])

      assert is_list(GoalStack.stack())
    end
  end
end
