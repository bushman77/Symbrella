defmodule Core.Response.ReportedLocationPipelineTest do
  use ExUnit.Case, async: false

  alias Core.Brain.WM.Comprehension
  alias Core.Response.SemanticStrategy
  alias Core.Semantic.ProvisionalInterpretation
  alias Db.BrainCell
  import Ecto.Query

  setup do
    old = Application.fetch_env(:core, :llm_inference_enabled?)
    Application.put_env(:core, :llm_inference_enabled?, false)
    on_exit(fn ->
      case old do
        {:ok, value} -> Application.put_env(:core, :llm_inference_enabled?, value)
        :error -> Application.delete_env(:core, :llm_inference_enabled?)
      end
    end)

    session = "location-#{System.unique_integer([:positive])}"
    owner = session <> "-owner"
    old_owner = Application.fetch_env(:symbrella, :memory_owner_id)
    Application.put_env(:symbrella, :memory_owner_id, owner)

    on_exit(fn ->
      Brain.defocus(Comprehension.frame_id(session))
      case old_owner do
        {:ok, value} -> Application.put_env(:symbrella, :memory_owner_id, value)
        :error -> Application.delete_env(:symbrella, :memory_owner_id)
      end
      Db.delete_all(from(e in Db.Episode, where: fragment("? ->> 'owner' = ?", e.meta, ^owner)))
    end)

    {:ok, session: session, owner: owner}
  end

  defp seed(word, pos) do
    cell =
      BrainCell.changeset(%BrainCell{}, %{
        id: "#{word}|#{pos}|p041", word: word, pos: pos, definition: "A test dictionary entry."
      })
      |> Db.insert!()

    on_exit(fn -> Db.delete!(cell) end)
  end

  defp turn(text, session, persist \\ false) do
    Core.resolve_input(text, mode: :prod, session_id: session, experience_origin: :user_turn,
      comprehension_wm?: true, response: :auto, persist_episodes: persist,
      execute_agency_commands?: false)
  end

  test "both live key-and-box exchanges keep the reported container and its source", %{session: sid} do
    seed("key", "noun")
    seed("box", "noun")
    seed("blue", "adjective")

    for container <- ["the box", "the blue box"] do
      statement = "The key is in #{container}."
      first = turn(statement, sid)
      digest = :crypto.hash(:sha256, statement) |> Base.encode16(case: :lower)
      assert %{source_turn_sha256: ^digest, relation: :in, container: ^container,
               subject: "key", factual_authority?: false} = first.wm_context.reported_location
      assert first.response_meta.response_reflection.strategy_operation == :acknowledge_location

      second = turn("Where is the key?", sid)
      assert second.response_text == "You said the key is in #{container}."
      assert %{strategy_operation: :answer_location, source_turn_sha256: ^digest,
               factual_claims?: false, llm_called?: false} = second.response_meta.response_reflection
    end
  end

  test "different subjects and different sessions cannot supply the answer", %{session: sid} do
    seed("coin", "noun")
    seed("jar", "noun")
    report = turn("The coin is in a jar.", sid)
    assert report.wm_context.reported_location.container == "a jar"

    other = sid <> "-other"
    on_exit(fn -> Brain.defocus(Comprehension.frame_id(other)) end)
    isolated = turn("Where is the coin?", other)
    refute isolated.wm_context.reported_location
    assert %{subject: "coin", basis: :explicit_location_question, factual_authority?: false} =
      isolated.wm_context.referential_focus
    refute isolated.response_text =~ "in a jar"
    forged = %{isolated | wm_context: report.wm_context}
    refute match?(%{realizer: :reported_location}, SemanticStrategy.select(forged))

    unrelated = turn("Where is the pencil?", sid)
    refute unrelated.wm_context.reported_location
    refute unrelated.response_text =~ "in a jar"
  end

  test "durable exact-relation recollection supplies live comprehension in a fresh session",
      %{session: sid, owner: owner} do
    seed("coin", "noun")
    seed("box", "noun")
    seed("blue", "adjective")

    statement = "The coin is in the blue box."
    first = turn(statement, sid, true)
    digest = first.wm_context.reported_location.source_turn_sha256
    assert %{report_schema: :bounded_containment_v1, source_turn_sha256: ^digest,
             episode_id: episode_id, location: "the blue box"} =
      Brain.Hippocampus.user_observation(owner, "coin")

    # Remove the original admitted frame. An exact previous question is not
    # an assertion and cannot supersede the location-bearing report.
    Brain.defocus(Comprehension.frame_id(sid))
    other = sid <> "-fresh"
    foreign = sid <> "-foreign"
    on_exit(fn ->
      Brain.defocus(Comprehension.frame_id(other))
      Brain.defocus(Comprehension.frame_id(foreign))
    end)

    result = turn("Where is the coin?", other)
    assert %{memory_source: :owner_scoped_hippocampal_report,
             source_episode_id: ^episode_id, recollection_scope: :cross_session,
             source_turn_sha256: ^digest, factual_authority?: false} =
      result.wm_context.reported_location
    assert result.wm_context.provisional_interpretation.referent_status == :candidate_owner_recollection
    refute :location in result.wm_context.provisional_interpretation.missing
    # The existing SpatialDialogue response path precedes SemanticStrategy
    # for explicit where-questions. Verify its provenance separately from
    # the admitted cognitive frame and the independently authorized plan.
    assert result.response_text == "According to what you told me, the coin is in the blue box."
    assert %{response_source: :symbolic_conversation,
             memory_source: :hippocampal_user_observation,
             retrieval_found?: true} = result.response_meta
    assert %{operation: :answer_location, status: :eligible,
             report: %{source_episode_id: ^episode_id, factual_authority?: false}} =
      plan = SemanticStrategy.select(result)
    assert {:ok, "You previously said the coin is in the blue box.",
             :symbolic_generation, reflection} =
      SemanticStrategy.realize(plan, result.sentence, %{risk_bucket: :low}, %{action: :answer}, result)
    assert %{strategy_operation: :answer_location, source_episode_id: ^episode_id,
             factual_claims?: false, llm_called?: false} = reflection

    repeat = turn("Where is the coin?", other)
    assert repeat.response_text == result.response_text
    assert %{episode_id: ^episode_id} = Brain.Hippocampus.user_observation(owner, "coin")

    Application.put_env(:symbrella, :memory_owner_id, owner <> "-different")
    denied = turn("Where is the coin?", foreign)
    refute denied.wm_context.reported_location
    refute denied.response_text =~ "blue box"
    refute match?(%{realizer: :reported_location},
      SemanticStrategy.select(%{denied | wm_context: result.wm_context}))
  end

  test "polar containment questions compare ordered reports and bind admitted focus", %{session: sid} do
    for {word, pos} <- [{"coin", "noun"}, {"box", "noun"}, {"drawer", "noun"},
      {"blue", "adjective"}, {"red", "adjective"}, {"is", "verb"},
      {"it", "pronoun"}, {"in", "preposition"}, {"the", "determiner"},
      {"anymore", "adverb"}], do: seed(word, pos)

    turn("The coin is in the blue box.", sid, true)
    turn("The coin is in the red drawer.", sid, true)
    # Reproduce the browser sequence: durable reports in one session,
    # then a new conversation starts with a location query and a pronoun.
    Brain.defocus(Comprehension.frame_id(sid))
    sid = sid <> "-browser"
    on_exit(fn -> Brain.defocus(Comprehension.frame_id(sid)) end)
    recalled = turn("Where is the coin?", sid)
    assert %{subject: "coin", basis: :explicit_location_question,
             source_episode_id: source_id, factual_authority?: false} =
      recalled.wm_context.referential_focus
    assert is_integer(source_id)

    result = turn("is it in the blue drawer anymore", sid)
    assert Enum.any?(result.sentence_signatures, &(&1.id == :polar_containment_question))
    refute Enum.any?(result.sentence_signatures, &(&1.id == :verb_particle_construction))
    refute Enum.any?(result.semantic_choices, &(Map.get(&1, :lemma) == "is it"))

    comparison = result.wm_context.location_comparison
    assert comparison.binding == :admitted_location_focus
    assert comparison.temporal_scope == :continuation
    assert comparison.status == :different_from_latest_report
    assert comparison.requested_container == "the blue drawer"
    assert comparison.latest_report.container == "the red drawer"
    assert comparison.previous_distinct_report.container == "the blue box"
    assert comparison.prior_requested_report == nil
    assert comparison.factual_authority? == false
    assert %{operation: :compare_location, status: :eligible} =
      plan = SemanticStrategy.select(result)
    assert {:ok, reply, :symbolic_generation, reflection} =
      SemanticStrategy.realize(plan, result.sentence, %{risk_bucket: :low}, %{action: :answer}, result)
    assert reply =~ "the blue box"
    assert reply =~ "the red drawer"
    assert reply =~ "no matching earlier report for the blue drawer"
    assert reflection.factual_claims? == false
    assert result.response_text =~ "the red drawer"

    current = turn("Is the coin in the red drawer?", sid)
    assert current.wm_context.location_comparison.status == :matches_latest_report
    historical = turn("Is the coin in the blue box anymore?", sid)
    assert historical.wm_context.location_comparison.prior_requested_report.container == "the blue box"
    assert historical.wm_context.location_comparison.status == :different_from_latest_report
    assert %{subject: "coin", basis: :explicit_location_question} =
      historical.wm_context.referential_focus

    # Comparisons have no reported_location, yet retain a scoped referent.
    assert historical.wm_context.reported_location == nil
    followup = turn("is it in the red drawer", sid)
    assert %{subject: "coin", binding: :admitted_location_focus,
             status: :matches_latest_report} = followup.wm_context.location_comparison
    assert %{subject: "coin", basis: :contextual_location_comparison} =
      followup.wm_context.referential_focus

    repeat = turn("is it in the blue box anymore", sid)
    assert repeat.wm_context.location_comparison.prior_requested_report.container == "the blue box"

    # An unsupported multi-subject turn cannot silently preserve old focus.
    ambiguous = turn("Where is the coin and the box?", sid)
    assert ambiguous.wm_context.referential_focus == nil
    denied = turn("is it in the red drawer", sid)
    refute Map.has_key?(denied.wm_context, :location_comparison)

    fresh = sid <> "-no-focus"
    on_exit(fn -> Brain.defocus(Comprehension.frame_id(fresh)) end)
    unresolved = turn("is it in the red drawer anymore", fresh)
    refute Map.has_key?(unresolved.wm_context, :location_comparison)
  end

  test "browser memory continuity admits subject with episodes disabled and binds subsequent pronouns",
      %{session: sid, owner: owner} do
    for {word, pos} <- [{"coin", "noun"}, {"box", "noun"}, {"drawer", "noun"},
      {"blue", "adjective"}, {"red", "adjective"}, {"is", "verb"},
      {"it", "pronoun"}, {"in", "preposition"}, {"the", "determiner"},
      {"anymore", "adverb"}], do: seed(word, pos)

    turn("The coin is in the blue box.", sid, true)
    turn("The coin is in the red drawer.", sid, true)
    history = Brain.Hippocampus.user_observation_history(owner, "coin", 8)
    assert [latest, earlier] = history
    assert latest.location == "the red drawer"
    assert earlier.location == "the blue box"

    browser = sid <> "-fast-path"
    on_exit(fn -> Brain.defocus(Comprehension.frame_id(browser)) end)
    Brain.defocus(Comprehension.frame_id(sid))

    # Invoke the actual comprehension-only entry point used by HomeLive
    # after a legacy hippocampal memory reply, rather than a normal turn.
    opts = Core.Brain.MemoryFastPathContinuity.options(browser)
    assert opts[:episodes] == false
    assert opts[:persist_episodes] == false
    assert opts[:hippocampus_encode?] == false
    assert opts[:response] == :off

    assert {:ok, si} =
      Core.Brain.MemoryFastPathContinuity.run("Where is the coin?", browser)
    assert si.wm_context.reported_location == nil
    assert %{subject: "coin", basis: :explicit_location_question,
             scope: :same_session, factual_authority?: false} = focus =
      si.wm_context.referential_focus
    refute Map.has_key?(focus, :source_episode_id)
    assert %{referential_focus: ^focus} = Comprehension.admitted_context(browser)
    assert Brain.Hippocampus.user_observation_history(owner, "coin", 8) == history

    followup = turn("is it in the blue drawer anymore", browser)
    assert %{subject: "coin", binding: :admitted_location_focus,
             status: :different_from_latest_report,
             requested_container: "the blue drawer",
             prior_requested_report: nil, latest_report: latest_report,
             previous_distinct_report: earlier_report, factual_authority?: false} =
      followup.wm_context.location_comparison
    assert latest_report.source_episode_id == latest.episode_id
    assert earlier_report.source_episode_id == earlier.episode_id

    current = turn("Is it in the red drawer?", browser)
    assert current.wm_context.location_comparison.status == :matches_latest_report
    historical = turn("Is it in the blue box anymore?", browser)
    assert historical.wm_context.location_comparison.prior_requested_report.source_episode_id ==
      earlier.episode_id
    assert Brain.Hippocampus.user_observation_history(owner, "coin", 8) == history
  end

  test "descriptive containment chains retain current source episodes and reject cycles",
      %{session: sid, owner: owner} do
    for {word, pos} <- [{"coin", "noun"}, {"drawer", "noun"}, {"desk", "noun"},
      {"box", "noun"}, {"red", "adjective"}, {"blue", "adjective"},
      {"wooden", "adjective"}, {"green", "adjective"}, {"is", "verb"},
      {"it", "pronoun"}, {"in", "preposition"}, {"the", "determiner"}], do: seed(word, pos)

    turn("The coin is in the red drawer.", sid, true)
    report = turn("The red drawer is in the wooden desk.", sid, true)
    assert %{subject: "red drawer", subject_surface: "the red drawer",
      container: "the wooden desk", factual_authority?: false} =
      report.wm_context.reported_location
    assert %{episode_id: drawer_id, object: "red drawer"} =
      Brain.Hippocampus.user_observation(owner, "red drawer")
    assert %{episode_id: coin_id} = Brain.Hippocampus.user_observation(owner, "coin")
    refute Brain.Hippocampus.user_observation(owner, "drawer")

    turn("The blue drawer is in the green box.", sid, true)
    assert %{location: "the green box"} = Brain.Hippocampus.user_observation(owner, "blue drawer")
    assert %{episode_id: ^drawer_id} = Brain.Hippocampus.user_observation(owner, "red drawer")

    browser = sid <> "-chain"
    on_exit(fn -> Brain.defocus(Comprehension.frame_id(browser)) end)
    Brain.defocus(Comprehension.frame_id(sid))

    result = turn("Is the coin in the wooden desk?", browser)
    assert %{status: :inferred_containment, containment_search: :matched_chain,
      derived_location: %{rule: :transitive_containment, source_episode_ids: [^coin_id, ^drawer_id],
        source: :derived_from_speaker_reports, container: "the wooden desk",
        factual_authority?: false} = proof} = result.wm_context.location_comparison
    assert Enum.map(proof.premises, & &1.subject) == ["coin", "red drawer"]
    assert result.response_text =~ "I infer"
    assert result.response_text =~ "the wooden desk"
    assert %{provenance: :derived_from_speaker_reports, factual_claims?: false,
      llm_called?: false} = result.response_meta.response_reflection
    assert %{episode_id: ^coin_id, location: "the red drawer"} =
      Brain.Hippocampus.user_observation(owner, "coin")
    assert length(Brain.Hippocampus.user_observation_history(owner, "coin", 8)) == 1

    explicit = turn("Is the red drawer in the wooden desk?", browser)
    assert %{subject: "red drawer", status: :matches_latest_report} =
      explicit.wm_context.location_comparison
    pronoun = turn("Is it in the wooden desk?", browser)
    assert %{subject: "red drawer", status: :matches_latest_report} =
      pronoun.wm_context.location_comparison

    wrong = turn("Is the coin in the green box?", browser)
    assert %{status: :different_from_latest_report, derived_location: nil} =
      wrong.wm_context.location_comparison

    turn("The red drawer is in the blue box.", sid, true)
    moved = turn("Is the coin in the wooden desk?", browser)
    assert %{status: :different_from_latest_report, derived_location: nil} =
      moved.wm_context.location_comparison
    updated = turn("Is the coin in the blue box?", browser)
    assert %{status: :inferred_containment, derived_location: %{source_episode_ids: [^coin_id, newer_id]}} =
      updated.wm_context.location_comparison
    refute newer_id == drawer_id

    turn("The blue box is in the red drawer.", sid, true)
    cyclic = turn("Is the coin in the blue box?", browser)
    assert %{status: :different_from_latest_report, containment_search: :cycle_detected,
      derived_location: nil} = cyclic.wm_context.location_comparison
    refute cyclic.response_text =~ "I infer"

    Application.put_env(:symbrella, :memory_owner_id, owner <> "-foreign")
    denied = turn("Is the coin in the blue box?", browser)
    refute Map.has_key?(denied.wm_context, :location_comparison)
  end

  test "only a whole affirmative statement with supported roles can introduce a report" do
    cells = for word <- ["coin", "jar"], do: %{norm: word, pos: "noun", id: "#{word}|noun|1"}
    input = fn text ->
      Core.Pipeline.Input.prepare(text)
      |> Map.merge(%{active_cells: cells, source: :prod, experience_origin: :user_turn})
    end

    assert %{operation: :report_location} = ProvisionalInterpretation.detect(input.("The coin is in a jar."))
    for text <- ["The coin is not in a jar.", "The coin is in a jar?", "If the coin is in a jar.",
                 "The coin is in a jar. Where is the coin?", "The coin is in a zorb.",
                 "The coin is in a zorb jar.", "\"The coin is in a jar.\""] do
      refute match?(%{operation: :report_location}, ProvisionalInterpretation.detect(input.(text)))
    end

    external = %{input.("The coin is in a jar.") | experience_origin: :colony_external}
    refute ProvisionalInterpretation.detect(external)
  end
end
