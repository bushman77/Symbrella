defmodule Core.Syntax.CandidatePruning do
  @moduledoc """
  Experimental P-058 pruning plan from current-turn replayed grammar.
  A complete finite clause and a supported role must agree with the
  dictionary-constrained POS tagger. Unresolved roles, other full parses
  with conflicting constraints, and live MWE spans are left alone.
  """
  alias Core.Syntax.{Signatures, RoleCompetition, PosTagger, SentenceCompetition}
  @finite [:finite_pp_clause, :finite_past_svo_candidate, :finite_present_svo_candidate]
  @compatible_full @finite ++ [:finite_past_locative_candidate]
  @features %{pos_noun: ["noun"], pos_noun_or_pronoun: ["noun", "pronoun"],
    pos_pronoun: ["pronoun"], pos_verb: ["verb"], simple_past: ["verb"],
    pos_preposition: ["preposition"], pos_proper_noun: ["proper_noun"],
    pos_determiner: ["determiner"], pos_adjective: ["adjective"]}

  def plan(si) when is_map(si) do
    nodes = Signatures.chart_nodes(si)
    original = List.wrap(Map.get(si, :sentence_signatures))
    sentence = Map.get(si, :sentence)
    if length(nodes) in 4..8 and length(original) <= 64 and is_binary(sentence) and
         Regex.match?(~r/\A\s*\p{L}+(?:\s+\p{L}+)*[.!]?\s*\z/u, sentence) and
         Enum.map(nodes, & &1.index) == Enum.to_list(0..(length(nodes) - 1)) do
      span = {0, length(nodes) - 1}
      fresh = Signatures.detect(si)
      complete = Enum.filter(fresh, &(Map.get(&1, :span) == span))
      finite = Enum.filter(complete, &(Map.get(&1, :id) in @finite))
      if length(finite) == 1 and length(fresh) <= 64 and
           Enum.all?(complete, &(&1 in original and Map.get(&1, :id) in @compatible_full)) do
        [signature] = finite
        replayed = si |> Map.put(:sentence_signatures, fresh) |> RoleCompetition.attach()
        roles = supported_roles(replayed)
        prior_roles = supported_roles(si)
        tags = PosTagger.tag_si(si) |> Map.new(&{&1.token_index, &1.tag})
        # Re-evaluate existing phrase competition rather than trusting a
        # stored rejection to remove a real alternative reading.
        mwe_checked = SentenceCompetition.attach(replayed)

        signature.roles
        |> Enum.sort_by(&elem(&1, 1))
        |> Enum.flat_map(fn {role, index} ->
          with %{status: :supported, pos: pos} <- Map.get(roles, index),
               %{status: :supported, pos: ^pos} <- Map.get(prior_roles, index),
               true <- role in [:subject_head, :predicate, :preposition, :object_head],
               true <- pos in ["noun", "verb", "preposition", "pronoun"],
               true <- Map.get(tags, index) == pos,
               true <- pos in positions(signature, role),
               true <- Enum.all?(complete, &compatible?(&1, index, pos)),
               false <- live_mwe?(si, mwe_checked, index),
               %{word: word} <- Enum.find(nodes, &(&1.index == index)) do
            [%{token_index: index, surface: word, pos: pos, role: role,
              signature: signature.id, span: span, reason: :replayed_structural_pos_incompatibility}]
          else
            _ -> []
          end
        end)
      else
        []
      end
    else
      []
    end
  end
  def plan(_), do: []

  defp supported_roles(si) do
    case Map.get(si, :role_competition) do
      %{source: :core_syntax_and_attested_dictionary_pos, roles: roles} when is_map(roles) -> roles
      _ -> %{}
    end
  end

  defp positions(signature, role) do
    signature.required_features |> Map.get(role, []) |> List.wrap()
    |> Enum.flat_map(&Map.get(@features, &1, [])) |> Enum.uniq()
  end

  defp compatible?(signature, index, pos) do
    Enum.all?(signature.roles, fn {role, slot} ->
      allowed = positions(signature, role)
      slot != index or allowed == [] or pos in allowed
    end)
  end

  defp live_mwe?(si, checked, index) do
    Enum.any?(List.wrap(Map.get(si, :mwe_lexicon)), fn unit ->
      case Map.get(unit, :span) do
        {first, last} when is_integer(first) and is_integer(last) ->
          first <= index and index <= last and
            not SentenceCompetition.reject_phrase?(checked, {first, last})
        _ -> true
      end
    end)
  end
end
