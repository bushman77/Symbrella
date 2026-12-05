defmodule Core.Response.ReportedLocationPipelineTest do
  use ExUnit.Case, async: false

  alias Core.Brain.WM.Comprehension
  alias Core.Response.SemanticStrategy
  alias Core.Semantic.ProvisionalInterpretation
  alias Db.BrainCell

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
    on_exit(fn -> Brain.defocus(Comprehension.frame_id(session)) end)
    {:ok, session: session}
  end

  defp seed(word, pos) do
    cell =
      BrainCell.changeset(%BrainCell{}, %{
        id: "#{word}|#{pos}|p041", word: word, pos: pos, definition: "A test dictionary entry."
      })
      |> Db.insert!()

    on_exit(fn -> Db.delete!(cell) end)
  end

  defp turn(text, session) do
    Core.resolve_input(text, mode: :prod, session_id: session, experience_origin: :user_turn,
      comprehension_wm?: true, response: :auto, persist_episodes: false,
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
    refute isolated.response_text =~ "in a jar"
    forged = %{isolated | wm_context: report.wm_context}
    refute match?(%{realizer: :reported_location}, SemanticStrategy.select(forged))

    unrelated = turn("Where is the pencil?", sid)
    refute unrelated.wm_context.reported_location
    refute unrelated.response_text =~ "in a jar"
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
