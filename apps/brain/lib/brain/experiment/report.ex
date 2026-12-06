defmodule Brain.Experiment.Report do
  @moduledoc "Bounded scalar measurements and descriptive phase summaries."

  @metrics [:luminance, :contrast, :edge_density, :saturation, :change_fraction,
    :top_left, :top_right, :bottom_left, :bottom_right, :mean_red, :mean_green, :mean_blue,
    :hue_0, :hue_1, :hue_2, :hue_3, :hue_4, :hue_5, :hue_6, :hue_7, :hue_8, :hue_9, :hue_10, :hue_11]
  @hue_keys [:hue_0, :hue_1, :hue_2, :hue_3, :hue_4, :hue_5, :hue_6, :hue_7, :hue_8, :hue_9, :hue_10, :hue_11]

  def metrics, do: @metrics

  def project(%{kind: :visual_features, source: :camera, observed_at_ms: observed,
      analyzed_at_ms: analyzed, frame_id: frame, method: method} = f)
      when is_integer(observed) and is_integer(analyzed) and analyzed >= observed and
           is_integer(frame) and method in [:opencv_v1, :grayscale_8x8] do
    m = f[:sensory_metrics] || %{}
    q = f[:quadrants] || %{}
    rgb = m[:mean_rgb] || %{}
    hue = case m[:hue_histogram] do
      values when is_list(values) and length(values) == 12 ->
        Map.new(Enum.zip(@hue_keys, values), fn {key, value} -> {key, fraction(value)} end)
      _ -> Map.new(@hue_keys, &{&1, nil})
    end
    %{observed_at_ms: observed, analyzed_at_ms: analyzed, frame_id: frame, method: method,
      luminance: fraction(f[:mean_luminance]), contrast: fraction(m[:contrast]),
      edge_density: fraction(m[:edge_density]), saturation: fraction(m[:mean_saturation]),
      change_fraction: fraction(f[:change_fraction]), top_left: fraction(q[:top_left]),
      top_right: fraction(q[:top_right]), bottom_left: fraction(q[:bottom_left]),
      bottom_right: fraction(q[:bottom_right]), mean_red: fraction(rgb[:red]),
      mean_green: fraction(rgb[:green]), mean_blue: fraction(rgb[:blue])}
    |> Map.merge(hue)
  end
  def project(_), do: nil

  # Half-open UTC observation intervals. Preparation and pauses have no window.
  def phase_for(windows, observed) when is_integer(observed) do
    Enum.find_value(windows, fn w ->
      if observed >= w.start_ms and (is_nil(w.end_ms) or observed < w.end_ms),
        do: w.phase
    end)
  end

  def summaries(phases, samples) do
    Enum.map(phases, fn phase ->
      rows = Enum.filter(samples, &(&1.phase == phase.id))
      methods =
        rows
        |> Enum.group_by(& &1.method)
        |> Enum.sort_by(fn {method, _} -> method end)
        |> Enum.map(fn {method, group} ->
          %{method: method, count: length(group),
            metrics: Map.new(@metrics, fn k ->
              {k, stats(Enum.map(group, &Map.get(&1, k)))}
            end)}
        end)
      %{id: phase.id, name: phase.name, count: length(rows), methods: methods}
    end)
  end

  defp fraction(x) when is_number(x) and x >= 0 and x <= 1, do: x
  defp fraction(_), do: nil

  defp stats(values) do
    xs = Enum.filter(values, &is_number/1)
    case xs do
      [] -> %{count: 0, mean: nil, min: nil, max: nil, stddev: nil}
      _ ->
        n = length(xs)
        mean = Enum.sum(xs) / n
        variance = Enum.sum(Enum.map(xs, fn x -> (x - mean) * (x - mean) end)) / n
        %{count: n, mean: mean, min: Enum.min(xs), max: Enum.max(xs),
          stddev: :math.sqrt(variance)}
    end
  end
end
