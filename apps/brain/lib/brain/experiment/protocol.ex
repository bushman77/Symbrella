defmodule Brain.Experiment.Protocol do
  @moduledoc "Declarative, human-operated sensory experiments. No cognitive inputs."

  def all, do: [visual()]

  def fetch("visual_stimulus_response"), do: {:ok, visual()}
  def fetch(_), do: {:error, :unknown_protocol}

  def visual do
    %{
      id: "visual_stimulus_response",
      name: "V-003 — Visual stimulus discrimination",
      phases: [
        phase(:baseline, "Stationary reference",
          "Keep the camera uncovered and stationary. Keep the scene as still as possible."),
        phase(:occlusion, "Cover the camera",
          "Cover only the lens completely. Hold the cover in place until the next preparation cue."),
        phase(:restoration, "Uncover the camera",
          "Remove the cover without moving the camera. Leave the scene unchanged."),
        phase(:left, "Coloured object — left",
          "Hold a brightly coloured object on the left side of the image. Keep it still."),
        phase(:right, "Coloured object — right",
          "Move the same object to the right side of the image and hold it still.")
      ]
    }
  end

  defp phase(id, name, instruction) do
    %{id: id, name: name, instruction: instruction,
      preparation_ms: 10_000, duration_ms: 30_000}
  end
end
