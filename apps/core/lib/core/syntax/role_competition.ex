defmodule Core.Syntax.RoleCompetition do
  @moduledoc """
  Read-only pre-LIFG adjudication of conflicting grammatical role hypotheses.

  Attach only evidence-backed POS support. Dictionary identities, words,
  sentence signatures, alternatives and factual truth remain unchanged.
  """
  alias Core.Pipeline.Trace

  @spec attach(map()) :: map()
  def attach(%{} = si) do
    # The Core-side evidence producer can inspect syntax and dictionary cells
    # without creating a Brain -> Core application dependency.
    predicate_proposals = Core.Syntax.PredicateEvidence.detect(si)
    nominal = Core.Syntax.NominalEvidence.detect(si)

    # Replay the new complete clause against original tokens and dictionary
    # morphology before any live role proposal is handed to Brain.
    signatures = List.wrap(Map.get(si, :sentence_signatures))
    fresh = if Enum.any?(signatures, &match?(%{id: :finite_pp_clause}, &1)),
      do: Core.Syntax.Signatures.finite_pp_clause(si), else: nil
    valid = Enum.reject(signatures, fn signature ->
      match?(%{id: :finite_pp_clause}, signature) and signature != fresh
    end)

    adjudicated =
      si
      |> Map.put(:sentence_signatures, valid)
      |> Map.put(:predicate_proposals, predicate_proposals)
      |> Map.put(:nominal_proposals, nominal.proposals)
      |> Brain.LIFG.RoleCompetition.resolve()

    argument_frames = Core.Syntax.ArgumentEvidence.detect(si, adjudicated, nominal)
    identifier_bindings =
      Core.Syntax.IdentifierBinding.detect(si, argument_frames, nominal)

    argument_compatibility =
      Brain.LIFG.ArgumentCompatibility.compare(
        argument_frames, Map.get(si, :active_cells, [])
      )

    result =
      adjudicated
      |> Map.put(:predicate_proposals, predicate_proposals)
      |> Map.put(:nominal_frames, nominal.frames)
      |> Map.put(:unresolved_tokens, nominal.unresolved_tokens)
      |> Map.put(:argument_frames, argument_frames)
      |> Map.put(:identifier_bindings, identifier_bindings)
      |> Map.put(:argument_compatibility, argument_compatibility)

    si
    |> Map.put(:role_competition, result)
    |> Trace.append(:role_competition,
      decision: cond do
        map_size(result.roles) > 0 -> :supported
        map_size(result.unresolved_roles) > 0 -> :unresolved
        true -> :abstained
      end,
      reason: :independent_grammatical_evidence_competition,
      meta: %{
        decisions: result.decisions,
        predicate_proposals: length(predicate_proposals),
        nominal_frames: length(nominal.frames),
        unresolved_code_tokens: length(nominal.unresolved_tokens),
        argument_frames: length(argument_frames),
        identifier_bindings: length(identifier_bindings),
        supported_count: map_size(result.roles),
        unresolved_grammar_count: map_size(result.unresolved_roles)
      })
  end

  def attach(si), do: si
end
