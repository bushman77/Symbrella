defmodule SymbrellaWeb.VisualTelemetry do
  @moduledoc """
  Bounded, read-only projection of the latest completed visual sensory sample.
  This is diagnostic context, not a perception, neuron activation receipt,
  cognitive input, or evidence of visual use in response generation.
  """
  @read_timeout 75
  @default_max_age 26_000

  def snapshot do
    snapshot(System.system_time(:millisecond))
  end

  def snapshot(at_ms) when is_integer(at_ms) do
    max_age = max_age_ms()
    result =
      try do
        GenServer.call(Brain.Visual.Cortex, :status, @read_timeout)
      catch
        :exit, {:timeout, _} -> {:error, :busy}
        :exit, _ -> {:error, :unavailable}
      end

    project(result, at_ms, max_age)
  end

  @doc false
  def project(status, at_ms, max_age \\ @default_max_age)

  def project(%{} = status, at_ms, max_age) do
    base = %{
      captured_at_ms: at_ms,
      max_age_ms: max_age,
      enabled?: status[:enabled?] == true,
      processed_count: count(status[:count]),
      failure_count: count(status[:failure_count]),
      dropped_count: count(status[:dropped_count]),
      last_error_at_ms: number(get(status[:last_error], :occurred_at_ms)),
      last_failure_at_ms: historical_failure_at(status[:last_failure], at_ms),
      last_failure_reason: historical_failure_reason(status[:last_failure], at_ms),
      consecutive_successes: count(status[:consecutive_successes]),
      sensory_baseline: baseline_at(status[:sensory_baseline], at_ms),
      used_in_response: false
    }

    sample = status[:last_features]
    observed = get(sample, :observed_at_ms)
    analyzed = get(sample, :analyzed_at_ms)

    cond do
      not base.enabled? ->
        Map.put(base, :sensory_status, :disabled)

      not is_map(sample) ->
        Map.put(base, :sensory_status, :waiting)

      not is_integer(observed) or not is_integer(analyzed) or
          observed > analyzed or analyzed > at_ms ->
        # A sample completed after the turn began is not historical evidence.
        Map.put(base, :sensory_status, :sample_not_available_at_capture)

      true ->
        age = at_ms - observed
        metrics = get(sample, :sensory_metrics)
        method = get(sample, :method)
        hue = get(metrics, :hue_histogram)
        hue = if is_list(hue) and length(hue) == 12 and Enum.all?(hue, &is_number/1),
          do: Enum.map(hue, &fraction/1), else: nil

        Map.merge(base, %{
          sensory_status: if(age > max_age, do: :stale, else: :fresh),
          frame_id: number(get(sample, :frame_id)),
          observed_at_ms: observed,
          analyzed_at_ms: analyzed,
          age_ms: age,
          processing_ms: analyzed - observed,
          method: if(method in [:opencv_v1, :grayscale_8x8], do: method, else: :unknown),
          actual_width: number(get(metrics, :actual_width)),
          actual_height: number(get(metrics, :actual_height)),
          fallback: not is_nil(get(metrics, :fallback_reason)),
          luminance: fraction(get(sample, :mean_luminance)),
          contrast: fraction(get(metrics, :contrast)),
          edge_density: fraction(get(metrics, :edge_density)),
          saturation: fraction(get(metrics, :mean_saturation)),
          change_fraction: fraction(get(sample, :change_fraction)),
          quadrants: fractions(get(sample, :quadrants), [:top_left, :top_right, :bottom_left, :bottom_right]),
          mean_rgb: fractions(get(metrics, :mean_rgb), [:red, :green, :blue]),
          hue_histogram: hue,
          semantic_status: :uninterpreted
        })
    end
  end

  def project(result, at_ms, max_age) do
    %{
      captured_at_ms: at_ms,
      max_age_ms: max_age,
      sensory_status: if(result == {:error, :busy}, do: :busy, else: :unavailable),
      used_in_response: false
    }
  end

  @doc "Human-readable diagnostic rows, shared by Brain and Explain."
  def rows(snapshot) when is_map(snapshot) do
    [
      {"Sensory status", snapshot[:sensory_status]},
      {"Snapshot UTC", utc(snapshot[:captured_at_ms])},
      {"Cortex enabled", snapshot[:enabled?]},
      {"Observations processed", snapshot[:processed_count]},
      {"Processing failures", snapshot[:failure_count]},
      {"Dropped observations", snapshot[:dropped_count]},
      {"Current processing error UTC", utc(snapshot[:last_error_at_ms])},
      {"Last historical failure UTC", utc(snapshot[:last_failure_at_ms])},
      {"Last historical failure category", snapshot[:last_failure_reason]},
      {"Consecutive successful analyses (since last failure)", snapshot[:consecutive_successes]},
      {"Rolling sensory window capacity", get(snapshot[:sensory_baseline], :window_limit)},
      {"Retained successful measurements", get(snapshot[:sensory_baseline], :sample_count)},
      {"Rolling window observed span (ms)", get(snapshot[:sensory_baseline], :span_ms)},
      {"Rolling change sampling method", get(snapshot[:sensory_baseline], :method)},
      {"Valid comparable change measurements", get(get(snapshot[:sensory_baseline], :change), :count)},
      {"Rolling change minimum", get(get(snapshot[:sensory_baseline], :change), :min)},
      {"Rolling change maximum", get(get(snapshot[:sensory_baseline], :change), :max)},
      {"Rolling change mean", get(get(snapshot[:sensory_baseline], :change), :mean)},
      {"Rolling change population standard deviation", get(get(snapshot[:sensory_baseline], :change), :stddev)},
      {"Frame ID", snapshot[:frame_id]},
      {"Frame observed UTC", utc(snapshot[:observed_at_ms])},
      {"Analysis completed UTC", utc(snapshot[:analyzed_at_ms])},
      {"Frame age (ms)", snapshot[:age_ms]},
      {"Stale threshold (ms)", snapshot[:max_age_ms]},
      {"Processing latency (ms)", snapshot[:processing_ms]},
      {"Processing method", snapshot[:method]},
      {"Actual decoded width", snapshot[:actual_width]},
      {"Actual decoded height", snapshot[:actual_height]},
      {"Fallback used", snapshot[:fallback]},
      {"Mean luminance", snapshot[:luminance]},
      {"Contrast", snapshot[:contrast]},
      {"Edge density", snapshot[:edge_density]},
      {"Mean saturation", snapshot[:saturation]},
      {"Pixel difference", snapshot[:change_fraction]},
      {"Top-left luminance", get(snapshot[:quadrants], :top_left)},
      {"Top-right luminance", get(snapshot[:quadrants], :top_right)},
      {"Bottom-left luminance", get(snapshot[:quadrants], :bottom_left)},
      {"Bottom-right luminance", get(snapshot[:quadrants], :bottom_right)},
      {"Mean red", get(snapshot[:mean_rgb], :red)},
      {"Mean green", get(snapshot[:mean_rgb], :green)},
      {"Mean blue", get(snapshot[:mean_rgb], :blue)},
      {"Hue histogram (12 bins, fraction of frame)", snapshot[:hue_histogram]},
      {"Semantic status", snapshot[:semantic_status]}
    ]
    |> Enum.map(fn {label, value} -> {label, display(value)} end)
  end

  def explain_section(nil) do
    %{key: :visual_sensory_context, title: "Visual sensory context",
      tag: "not captured", hint: "No historical visual telemetry was captured for this message.",
      items: []}
  end

  def explain_section(%{} = snapshot) do
    %{
      key: :visual_sensory_context,
      title: "Visual sensory context",
      tag: display(snapshot[:sensory_status]),
      hint: "Read-only snapshot at user-message receipt. Freshness describes the latest analyzed sample, not proof of camera connectivity. Visual evidence was not used to reason about or generate the response.",
      items: Enum.map(rows(snapshot), fn {label, body} -> %{label: label, body: body} end) ++
        [%{label: "Used in response reasoning", body: "No"}]
    }
  end

  # Do not attribute statistics or failure details from after message receipt.
  # Keep only fixed-shape scalar summaries, never frame buffers or histories.
  defp baseline_at(%{newest_analyzed_at_ms: analyzed} = baseline, at_ms)
       when is_nil(analyzed) or (is_integer(analyzed) and analyzed <= at_ms) do
    %{
      window_limit: count(baseline[:window_limit]),
      sample_count: count(baseline[:sample_count]),
      span_ms: count(baseline[:span_ms]),
      method: if(baseline[:method] in [:opencv_v1, :grayscale_8x8], do: baseline[:method], else: nil),
      change: %{
        count: count(get(baseline[:change], :count)),
        min: fraction(get(baseline[:change], :min)),
        max: fraction(get(baseline[:change], :max)),
        mean: fraction(get(baseline[:change], :mean)),
        stddev: fraction(get(baseline[:change], :stddev))
      }
    }
  end

  defp baseline_at(_, _), do: nil

  defp historical_failure_at(%{occurred_at_ms: time}, at_ms)
       when is_integer(time) and time <= at_ms, do: time
  defp historical_failure_at(_, _), do: nil

  defp historical_failure_reason(failure, at_ms) do
    if historical_failure_at(failure, at_ms) do
      # Never put arbitrary sampler error strings, paths, or nested data in
      # chat diagnostics. Expose the error category only.
      case get(failure, :reason) do
        reason when is_atom(reason) -> reason
        {category, _} when is_atom(category) -> category
        _ -> :unclassified
      end
    end
  end

  defp max_age_ms do
    config = Application.get_env(:brain, Brain.Camera, [])
    case config do
      opts when is_list(opts) ->
        valid_ms(Keyword.get(opts, :interval_ms), 10_000) +
          valid_ms(Keyword.get(opts, :timeout_ms), 11_000) + 5_000
      _ -> @default_max_age
    end
  end

  defp valid_ms(value, _) when is_integer(value) and value > 0, do: value
  defp valid_ms(_, default), do: default
  defp get(map, key) when is_map(map), do: Map.get(map, key)
  defp get(_, _), do: nil
  defp number(value) when is_number(value), do: value
  defp number(_), do: nil
  defp count(value) when is_integer(value) and value >= 0, do: value
  defp count(_), do: nil
  defp fraction(value) when is_number(value) and value >= 0 and value <= 1, do: value
  defp fraction(_), do: nil
  defp fractions(map, keys), do: Map.new(keys, &{&1, fraction(get(map, &1))})
  defp utc(ms) when is_integer(ms) do
    case DateTime.from_unix(ms, :millisecond) do
      {:ok, time} -> DateTime.to_iso8601(time)
      _ -> nil
    end
  end
  defp utc(_), do: nil
  defp display(nil), do: "Unavailable"
  defp display(value) when is_boolean(value), do: if(value, do: "Yes", else: "No")
  defp display(value) when is_atom(value), do: Atom.to_string(value)
  defp display(value) when is_float(value), do: :erlang.float_to_binary(value, decimals: 6)
  defp display(value) when is_integer(value), do: Integer.to_string(value)
  defp display(value) when is_binary(value), do: value
  defp display(value) when is_list(value), do: Enum.map_join(value, ", ", &display/1)
  defp display(_), do: "Unavailable"
end
