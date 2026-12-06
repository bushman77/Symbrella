defmodule Core.Semantic.PartialConceptual do
  @moduledoc """
  Provisional constituent constructions, distinct from verified sentence meaning.
  Current-turn signature and candidate evidence must reproduce the cohort.
  """
  alias Brain.LIFG.RelationalFeedback
  alias Core.Syntax.Signatures

  def derive(si) when is_map(si) do
    feedback = Map.get(si, :lifg_feedback) || %{}
    report = Map.get(feedback, :conceptual_competition) || %{}
    edges = List.wrap(Map.get(report, :edges))
    signatures = List.wrap(Map.get(si, :sentence_signatures))
    expected = Enum.flat_map(edges, fn
      %{conceptual_cohort: %{} = cohort} -> [cohort]
      _ -> []
    end)

    if Map.get(feedback, :mode) == :bounded_reanalysis and
         Map.get(report, :status) == :evaluated and
         length(expected) in 1..4 and length(signatures) <= 64 do
      fresh = RelationalFeedback.conceptual(si, Signatures.detect(si), [])
      fresh.edges |> Enum.flat_map(fn
        %{conceptual_cohort: %{} = cohort} ->
          if cohort in expected, do: [construction(cohort)], else: []
        _ -> []
      end) |> Enum.uniq() |> Enum.take(4)
    else
      []
    end
  end
  def derive(_), do: []

  defp construction(cohort) do
    %{kind: :provisional_nominal_property, scope: :constituent,
      source: :replayed_signature_and_dictionary_pair_evidence,
      signature: :noun_phrase, span: cohort.span,
      head_index: cohort.head_index, modifier_index: cohort.modifier_index,
      category: cohort.category, modifier_id: cohort.modifier_id,
      supported_head_ids: cohort.supported_head_ids,
      property: cohort.property, category_margin: cohort.category_margin,
      conceptual_status: :provisionally_supported, exact_sense_status: :unresolved,
      formally_verified?: false, factual_authority?: false}
  end

  def verified(si) when is_map(si) do
    saved = Map.get(Map.get(si, :lifg_feedback) || %{}, :partial_constructions)
    if is_list(saved) and saved != [] and saved == derive(si), do: saved, else: []
  end
  def verified(_), do: []
end
