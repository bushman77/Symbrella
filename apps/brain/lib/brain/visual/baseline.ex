defmodule Brain.Visual.Baseline do
  @moduledoc """
  Bounded in-memory sensory history. Statistics describe successful samples,
  not motion detection, habituation, or perceptual significance.
  """
  @limit 60

  def limit, do: @limit

  @doc "Retain at most 60 successful measurements, newest first."
  def append(history, features) do
    sample = Map.take(features, [
      :frame_id, :observed_at_ms, :analyzed_at_ms, :method,
      :mean_luminance, :change_fraction
    ])
    Enum.take([sample | history], @limit)
  end

  @doc """
  Population statistics for valid changes from the latest sampling method.
  A missing comparison is excluded, not counted as zero. Elapsed time is
  the measured span of retained observations, not an assumed cadence.
  """
  def summarize(history) do
    newest = List.first(history) || %{}
    oldest = List.last(history) || %{}
    method = newest[:method]
    changes =
      history
      |> Enum.filter(&(&1[:method] == method))
      |> Enum.map(& &1[:change_fraction])
      |> Enum.filter(&(is_number(&1) and &1 >= 0 and &1 <= 1))

    %{
      window_limit: @limit,
      sample_count: length(history),
      method: method,
      oldest_observed_at_ms: oldest[:observed_at_ms],
      newest_observed_at_ms: newest[:observed_at_ms],
      newest_analyzed_at_ms: newest[:analyzed_at_ms],
      span_ms: span(oldest[:observed_at_ms], newest[:observed_at_ms]),
      change: statistics(changes)
    }
  end

  defp statistics([]), do: %{count: 0, min: nil, max: nil, mean: nil, stddev: nil}

  defp statistics(values) do
    count = length(values)
    mean = Enum.sum(values) / count
    variance = Enum.reduce(values, 0.0, fn value, acc ->
      acc + (value - mean) * (value - mean)
    end) / count

    %{count: count, min: Enum.min(values), max: Enum.max(values),
      mean: mean, stddev: :math.sqrt(variance)}
  end

  defp span(first, last) when is_integer(first) and is_integer(last) and last >= first,
    do: last - first

  defp span(_, _), do: nil
end
