defmodule Brain.LIFG.CompetitionMetrics do
  @moduledoc """
  P-059: describe the actual, complete Stage1 softmax competition before
  reliability caps, rounding, or downstream compatibility tie-breaks.

  Scores are relative competitive weights, not calibrated correctness
  probabilities. Neither a separated rank nor a singleton verifies meaning.
  A bounded list of tied IDs is diagnostic, not an elimination instruction.
  """
  @tie_epsilon 1.0e-6
  @mass_tolerance 1.0e-5
  @max_candidates 256
  @max_tied_ids 16

  @doc "Measure a complete distribution. Never renormalize a truncated slate."
  def measure(rows, opts \\ []) do
    pruned? = Keyword.get(opts, :structurally_pruned?, false) == true
    base = %{source: :stage1_uncapped_softmax, structurally_pruned?: pruned?,
      score_kind: if(pruned?, do: :conditional_on_structural_pruning, else: :competitive_weight),
      exact_sense_verified?: false, factual_authority?: false}

    if valid?(rows) do
      # Stable sorting preserves Stage1's original ordering of exact ties.
      # The first ID remains merely a ranked representative, never a proof.
      ranked = Enum.sort_by(rows, fn {_, p} -> -p end)
      [{top_id, top} | rest] = ranked
      n = length(ranked)
      tied = Enum.take_while(ranked, fn {_, p} -> top - p <= @tie_epsilon end)
      second = case rest do
        [{_, p} | _] -> p
        [] -> nil
      end
      gap = if is_number(second), do: top - second
      entropy = if n > 1 do
        sum = Enum.reduce(ranked, 0.0, fn {_, p}, acc ->
          if p > 0, do: acc + p * :math.log(p), else: acc
        end)
        max(0.0, min(1.0, -sum / :math.log(n)))
      end
      status = cond do
        n == 1 and pruned? -> :pruned_singleton
        n == 1 -> :singleton
        length(tied) > 1 -> :tied
        true -> :separated
      end

      Map.merge(base, %{status: status, candidate_count: n, top_id: top_id,
        top_probability: top, runner_up_probability: second,
        absolute_margin: gap, relative_margin: if(is_number(gap), do: gap / top),
        normalized_entropy: entropy, tie_epsilon: @tie_epsilon,
        tied_count: length(tied), tied_candidate_ids: tied |> Enum.take(@max_tied_ids) |> Enum.map(&elem(&1, 0)),
        tied_ids_truncated?: length(tied) > @max_tied_ids,
        exact_sense_status: if(status in [:tied, :pruned_singleton], do: :unresolved, else: :not_verified)})
    else
      Map.merge(base, %{status: :distribution_unavailable, exact_sense_status: :unresolved})
    end
  end

  defp valid?(rows) when is_list(rows) and length(rows) in 1..@max_candidates do
    Enum.all?(rows, fn
      {id, p} when is_binary(id) and is_number(p) -> p >= 0.0 and p <= 1.0
      _ -> false
    end) and
      length(Enum.uniq_by(rows, &elem(&1, 0))) == length(rows) and
      abs(Enum.sum(Enum.map(rows, &elem(&1, 1))) - 1.0) <= @mass_tolerance
  end
  defp valid?(_), do: false

  @doc """
  View the Stage1 evidence against the CURRENT selected ID. Later reanalysis
  can change that ID or its scores; this never describes old metrics as a
  newly measured posterior. No stored metric is used to verify a sense.
  Legacy choices without metrics remain unchanged.
  """
  def for_choice(%{lexical_competition: %{source: :stage1_uncapped_softmax} = report} = choice) do
    selected = Map.get(choice, :id) || Map.get(choice, :chosen_id)
    changed? = is_binary(selected) and is_binary(Map.get(report, :top_id)) and
      selected != report.top_id
    revised? = Map.get(choice, :relational_feedback_uncertain?, false) == true or
      Map.get(choice, :synaptic_feedback_uncertain?, false) == true
    status = cond do
      Map.get(report, :status) in [:tied, :pruned_singleton, :distribution_unavailable] -> :unresolved
      changed? or revised? -> :unresolved
      true -> :not_verified
    end
    Map.merge(report, %{selected_id: selected, selected_differs_from_ranked_top?: changed?,
      later_uncertain_revision?: revised?, exact_sense_status: status,
      exact_sense_verified?: false, factual_authority?: false})
  end
  def for_choice(_), do: nil

  @doc "Do not promote a content choice with unresolved competition to strong lexical selection."
  def unresolved?(choice) do
    match?(%{exact_sense_status: :unresolved}, for_choice(choice))
  end
end
