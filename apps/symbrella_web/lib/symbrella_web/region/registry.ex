# apps/symbrella_web/lib/symbrella_web/region/registry.ex
defmodule SymbrellaWeb.Region.Registry do
  @moduledoc false

  @mask_path Path.expand("../../../priv/static/images/brain_regions.svg", __DIR__)
  @external_resource @mask_path
  @mask_paths if File.exists?(@mask_path), do: File.read!(@mask_path), else: ""

  # List of intended region modules. It's OK if some aren't defined yet.
  @modules [
    SymbrellaWeb.Region.Frontal,
    SymbrellaWeb.Region.Temporal,
    SymbrellaWeb.Region.Cerebellum,
    SymbrellaWeb.Region.Prefrontal,
    SymbrellaWeb.Region.Dlpfc,
    SymbrellaWeb.Region.Vmpfc,
    SymbrellaWeb.Region.Dmpfc,
    SymbrellaWeb.Region.Fpc,
    SymbrellaWeb.Region.Lifg,
    SymbrellaWeb.Region.Ofc,
    SymbrellaWeb.Region.Acc,
    SymbrellaWeb.Region.Thalamus,
    SymbrellaWeb.Region.BasalGanglia,
    SymbrellaWeb.Region.Hippocampus,
    SymbrellaWeb.Region.Pmtg,
    SymbrellaWeb.Region.Atl,
    SymbrellaWeb.Region.Salience,
    SymbrellaWeb.Region.VisualCortex
  ]

  @shape_defaults %{
    path: "",
    colors: {"#94A3B8", "#64748B"},
    anchor: {0, 0},
    tweak: %{dx: 0, dy: 0, s: 1.0}
  }

  @meta_defaults %{
    subtitle: "Module Summary",
    desc: "Overview of the selected module.",
    modules: [],
    telemetry: [],
    config_examples: [],
    related: []
  }

  # Source-verified architecture relationships. These describe the implementation
  # structure, *not* proof that a function executed during a chat turn.
  # :planner_reference is a dynamically dispatched configured planner.
  # :telemetry_subscription is a declared listener, not a signal receipt.
  @source_relations [
    %{from: :frontal, to: :prefrontal, kind: :grouping, source: "Brain.Frontal.status/0"},
    %{from: :prefrontal, to: :dlpfc, kind: :planner_reference, source: "Brain.Prefrontal.@planners: Brain.DLPFC.Policy.choose_policy/1"},
    %{from: :prefrontal, to: :vmpfc, kind: :planner_reference, source: "Brain.Prefrontal.@planners: Brain.VmPFC.compute_utility/1"},
    %{from: :prefrontal, to: :fpc, kind: :planner_reference, source: "Brain.Prefrontal.@planners: Brain.FPC.plan_branches/1"},
    %{from: :prefrontal, to: :dmpfc, kind: :planner_reference, source: "Brain.Prefrontal.@planners: Brain.DmPFC.calibrate_confidence/1"},
    %{from: :prefrontal, to: :ofc, kind: :grouping, source: "Brain.Prefrontal.status/0 children"},
    %{from: :lifg, to: :cerebellum, kind: :direct_call, source: "Brain.LIFG.Stage1.cereb_calibrate/4 → Brain.Cerebellum.calibrate_scores/4"},
    %{from: :dlpfc, to: :thalamus, kind: :telemetry_subscription, source: "Brain.DLPFC.init/1 subscribes to [:brain, :thalamus, :curiosity, :decision]"}
  ]

  # Registry-owned meta. These values override module-provided meta (if any).
  @meta_by_key %{
    visual_cortex: %{
      subtitle: "Primary Visual Sensory Features",
      desc: "Read-only diagnostics for pixel-derived brightness, contrast, color, edges and change. No object identity, semantic interpretation, or cognitive admission.",
      modules: [Brain.Visual.Cortex, Brain.Visual.OpenCVAdapter, Brain.Visual.LumaSampler],
      telemetry: [[:brain, :visual, :features], [:brain, :visual, :error]],
      related: [],
      config_examples: ["SYMBRELLA_VISION_OPENCV=1"]
    },
    lifg: %{
      related: [:pmtg, :atl, :acc],
      subtitle: "Competitive Sense Selection",
      desc:
        "Selects the winning sense per token from si.sense_candidates with boundary guards and scoring " <>
          "(lex_fit, rel_prior, activation, intent_bias).",
      modules: [Brain.LIFG, Brain.LIFG.Stage1],
      telemetry: [
        [:brain, :lifg, :stage1, :score],
        [:brain, :lifg, :stage1, :winner],
        [:brain, :lifg, :stage1, :boundary_drop],
        [:brain, :lifg, :stage1, :chargram_violation]
      ],
      config_examples: [
        "config :brain, :lifg_defaults, margin_threshold: 0.15",
        "config :brain, :lifg_stage1_scores_mode, :all",
        "config :brain, :lifg_stage1_mwe_fallback, true"
      ]
    },
    pmtg: %{
      related: [:lifg, :temporal],
      subtitle: "Lexical Retrieval Boost",
      desc:
        "Boosts/recovers sense candidates before LIFG using retrieval heuristics when confidence is low " <>
          "or tokens are needy.",
      modules: [Brain.PMTG],
      telemetry: [
        [:brain, :pmtg, :boost],
        [:brain, :pmtg, :no_mwe_senses]
      ],
      config_examples: [
        "config :brain, pmtg_mode: :boost",
        "config :brain, pmtg_margin_threshold: 0.15"
      ]
    },
    hippocampus: %{
      related: [:atl, :temporal, :prefrontal],
      subtitle: "Episodic Recall",
      desc:
        "Stores and recalls episodes; can attach recall evidence to bias selection and planning. " <>
          "Supports memory/db/hybrid recall modes.",
      modules: [Brain.Hippocampus],
      telemetry: [
        [:brain, :hippocampus, :recall],
        [:brain, :hippocampus, :write]
      ],
      config_examples: [
        "config :brain, episodes_mode: :on",
        "config :brain, :hippo_db_defaults, recall_source: :memory, recall_k: 8"
      ]
    },
    acc: %{
      related: [:lifg, :salience, :prefrontal],
      subtitle: "Conflict Monitor",
      desc:
        "Tracks competition/conflict signals and helps decide when to escalate or tighten thresholds.",
      modules: [Brain.ACC],
      telemetry: [[:brain, :acc, :conflict]],
      config_examples: ["config :brain, acc_conflict_tau: 0.50"]
    },
    salience: %{
      related: [:acc, :prefrontal, :thalamus],
      subtitle: "Conversational Attention and Salience",
      desc:
        "Brain.Attention scores scoped goal-term relevance for the Basal Ganglia WM gate. " <>
          "Brain.Salience combines novelty, conflict and WM load for prefrontal control. " <>
          "The current user-established subject is retained by Core.Brain.WM.Comprehension, " <>
          "not promoted to verified fact or stored as a global attention goal.",
      modules: [Brain.Attention, Brain.Salience, Core.Brain.WM.Comprehension],
      telemetry: [
        [:core, :wm, :attention],
        [:brain, :gate, :decision],
        [:brain, :salience, :boost]
      ],
      config_examples: [
        "Brain.focus([candidate], attention: %{goal_terms: [topic]})",
        "Brain.snapshot_wm()"
      ]
    },
    thalamus: %{
      related: [:salience, :basal_ganglia],
      subtitle: "Routing & Gating",
      desc:
        "Routes signals between regions and participates in gating policies (attention/WM routing).",
      modules: [Brain.Thalamus],
      telemetry: [[:brain, :thalamus, :curiosity, :decision]],
      config_examples: []
    },
    basal_ganglia: %{
      related: [:thalamus, :prefrontal],
      subtitle: "Action Selection",
      desc:
        "Action selection and gating signals (what enters focus/WM; inhibit/permit competing actions).",
      modules: [Brain.BasalGanglia],
      telemetry: [[:brain, :gate, :decision]],
      config_examples: []
    },
    # Existing conceptual associations remain distinct from source references.
    atl: %{related: [:lifg, :temporal, :hippocampus],
      modules: [Brain.ATL, Core.Brain.ATL]},
    frontal: %{
      subtitle: "Frontal Grouping",
      desc: "Pure grouping facade; child regions hold the actual cognitive state.",
      modules: [Brain.Frontal]
    },
    prefrontal: %{
      related: [:acc, :salience, :basal_ganglia],
      subtitle: "Prefrontal Control Aggregator",
      desc: "Pure planner aggregation; consults available policy, utility, branch and calibration modules via guarded dynamic dispatch.",
      modules: [Brain.Prefrontal, Core.Brain.Prefrontal]
    },
    fpc: %{
      subtitle: "Branch and Switch Planning",
      desc: "Stateless planner for alternate branch budget and switching delay.",
      modules: [Brain.FPC],
      telemetry: [[:brain, :fpc, :branch]]
    },
    dlpfc: %{
      subtitle: "Goal and Curiosity Control",
      desc: "Observes Thalamus decisions and curiosity proposals; execution is gated by configuration.",
      modules: [Brain.DLPFC, Brain.DLPFC.Policy],
      telemetry: [[:brain, :dlpfc, :proposal_cached], [:brain, :dlpfc, :heard]]
    },
    vmpfc: %{
      subtitle: "Utility and Exploration",
      desc: "Pure planner for longer-horizon utility and exploration rates.",
      modules: [Brain.VmPFC],
      telemetry: [[:brain, :vmpfc, :utility]]
    },
    dmpfc: %{
      subtitle: "Confidence Calibration",
      desc: "Pure performance monitor for confidence scale and conflict sensitivity.",
      modules: [Brain.DmPFC],
      telemetry: [[:brain, :dmpfc, :calibration]]
    },
    ofc: %{
      subtitle: "Proposal Value Estimation",
      desc: "Curiosity proposal valuation informed by mood; listens to proposal and mood telemetry.",
      modules: [Brain.OFC],
      telemetry: [[:brain, :ofc, :value]]
    },
    cerebellum: %{
      subtitle: "LIFG Score Calibration",
      desc: "Candidate score calibration and bounded online learning in support of LIFG Stage 1.",
      modules: [Brain.Cerebellum],
      telemetry: [[:brain, :cerebellum, :lifg, :predict], [:brain, :cerebellum, :lifg, :learn]]
    },
    temporal: %{
      subtitle: "Temporal Context Window",
      desc: "Runtime temporal context window with push, prune and status telemetry.",
      modules: [Brain.Temporal],
      telemetry: [[:brain, :temporal, :pushed], [:brain, :temporal, :pruned], [:brain, :temporal, :status]]
    },
    amygdala: %{related: [:salience, :hippocampus]},
    bg: %{
      subtitle: "Action Selection",
      desc:
        "Action selection and gating signals (what enters focus/WM; inhibit/permit competing actions).",
      modules: [Brain.BasalGanglia],
      telemetry: [[:brain, :gate, :decision]],
      config_examples: []
    }
  }

  # ── Public: SVG Region discovery ───────────────────────────────────────────

  # Runtime-only discovery (no compile-time calls to region modules).
  # Accepts modules that expose either:
  #   • defn/0   OR
  #   • key/0, path/0, colors/0, anchor/0, tweak/0
  def modules do
    @modules
    |> Enum.uniq()
    |> Enum.filter(&region_module?/1)
  end

  def keys, do: Map.keys(by_key_map())
  def available?(key), do: Map.has_key?(by_key_map(), key)
  def module_for(key), do: Map.get(by_key_map(), key)

  @doc "Declared source-backed relationships, not observed runtime execution."
  def source_relations, do: @source_relations

  # Safe definition fetch (with sensible defaults if a module is missing).
  # If a region module implements defn/0 we use it directly; otherwise we
  # assemble a defn map from the individual functions.
  def defn(key) when is_atom(key) do
    base = @shape_defaults

    result =
      case module_for(key) do
        nil ->
          base

        mod ->
          if function_exported?(mod, :defn, 0) do
            safe_apply(mod, :defn, %{}) || %{}
          else
            %{
              path: safe_apply(mod, :path, "") || "",
              colors: safe_apply(mod, :colors, base.colors) || base.colors,
              anchor: safe_apply(mod, :anchor, base.anchor) || base.anchor,
              tweak: safe_apply(mod, :tweak, base.tweak) || base.tweak
            }
          end
      end

    result
    |> ensure_shape_defaults()
    |> apply_mask_path(key)
    |> ensure_identity(key)
    |> ensure_meta_defaults()
    |> apply_meta_override(key)
    |> include_source_neighbors(key)
  end

  def mask_keys, do: Map.keys(mask_paths())

  # ── Labels & Brain process mapping ─────────────────────────────────────────

  @labels %{
    lifg: "LIFG",
    pmtg: "pMTG",
    atl: "ATL",
    acc: "ACC",
    ofc: "OFC",
    dlpfc: "DLPFC",
    vmpfc: "VMPFC",
    dmpfc: "DMPFC",
    fpc: "FPC",
    bg: "Basal Ganglia",
    basal_ganglia: "Basal Ganglia",
    hippocampus: "Hippocampus",
    thalamus: "Thalamus",
    cerebellum: "Cerebellum",
    frontal: "Frontal",
    temporal: "Temporal",
    prefrontal: "Prefrontal",
    salience: "Salience",
    visual_cortex: "Visual Cortex"
  }

  @doc """
  Human-friendly label for a region key.
  - Keeps acronyms UPPERCASE.
  - Falls back to Capitalized words for normal keys.
  """
  def label_for(key) when is_atom(key) do
    Map.get(@labels, key, key |> Atom.to_string() |> String.replace("_", " ") |> titlecase())
  end

  def label_for(key) when is_binary(key) do
    try do
      label_for(String.to_existing_atom(key))
    rescue
      _ -> key |> String.replace("_", " ") |> titlecase()
    end
  end

  @brain_process_map %{
    lifg: Brain.LIFG,
    pmtg: Brain.PMTG,
    atl: Brain.ATL,
    acc: Brain.ACC,
    ofc: Brain.OFC,
    dlpfc: Brain.DLPFC,
    vmpfc: Brain.VmPFC,
    dmpfc: Brain.DmPFC,
    fpc: Brain.FPC,
    bg: Brain.BasalGanglia,
    basal_ganglia: Brain.BasalGanglia,
    hippocampus: Brain.Hippocampus,
    cerebellum: Brain.Cerebellum,
    thalamus: Brain.Thalamus,
    occipital: Brain.Occipital,
    parietal: Brain.Parietal,
    frontal: Brain.Frontal,
    prefrontal: Brain.Prefrontal,
    temporal: Brain.Temporal,
    salience: Brain.Salience,
    visual_cortex: Brain.Visual.Cortex
  }

  @doc """
  Returns the **Brain** process module for a region key (used by BrainLive).
  - Uses explicit overrides for acronyms (e.g., :lifg -> Brain.LIFG).
  - Falls back to `Module.concat(Brain, Macro.camelize(key))` for normal names.
  """
  def process_for(key) when is_atom(key) do
    Map.get(@brain_process_map, key, Module.concat(Brain, Macro.camelize(Atom.to_string(key))))
  end

  def process_for(key) when is_binary(key) do
    atom =
      try do
        String.to_existing_atom(key)
      rescue
        ArgumentError -> nil
      end

    if atom, do: process_for(atom), else: nil
  end

  # ── internal helpers ───────────────────────────────────────────────────────

  defp ensure_shape_defaults(%{} = defn) do
    defn
    |> Map.put_new(:path, @shape_defaults.path)
    |> Map.put_new(:colors, @shape_defaults.colors)
    |> Map.put_new(:anchor, @shape_defaults.anchor)
    |> Map.put_new(:tweak, @shape_defaults.tweak)
  end

  defp apply_mask_path(%{} = defn, key) do
    case Map.get(mask_paths(), key) do
      path when is_binary(path) and path != "" -> Map.put(defn, :path, path)
      _ -> defn
    end
  end

  defp ensure_identity(%{} = defn, key) do
    lbl = label_for(key)

    defn
    |> Map.put_new(:key, key)
    |> Map.put_new(:label, lbl)
    |> Map.put_new(:title, lbl)
  end

  defp ensure_meta_defaults(%{} = defn) do
    defn
    |> Map.put_new(:subtitle, @meta_defaults.subtitle)
    |> Map.put_new(:desc, @meta_defaults.desc)
    |> Map.put_new(:modules, @meta_defaults.modules)
    |> Map.put_new(:telemetry, @meta_defaults.telemetry)
    |> Map.put_new(:config_examples, @meta_defaults.config_examples)
  end

  defp apply_meta_override(%{} = defn, key) do
    # allow :bg to shadow :basal_ganglia (or other alias keys)
    meta =
      Map.get(@meta_by_key, key) ||
        Map.get(@meta_by_key, alias_key(key)) ||
        %{}

    Map.merge(defn, meta)
  end

  defp include_source_neighbors(%{} = defn, key) do
    neighbors =
      for %{from: from, to: to} <- @source_relations,
          other = if(from == key, do: to, else: if(to == key, do: from, else: nil)),
          not is_nil(other),
          do: other

    related = (List.wrap(Map.get(defn, :related, [])) ++ neighbors) |> Enum.uniq()
    Map.put(defn, :related, related)
  end

  defp alias_key(:bg), do: :basal_ganglia
  defp alias_key(other), do: other

  defp by_key_map do
    modules()
    |> Enum.reduce(%{}, fn mod, acc ->
      key =
        cond do
          function_exported?(mod, :key, 0) ->
            safe_apply(mod, :key, nil)

          function_exported?(mod, :defn, 0) ->
            case safe_apply(mod, :defn, %{}) do
              %{key: k} when is_atom(k) -> k
              _ -> nil
            end

          true ->
            nil
        end

      if is_atom(key), do: Map.put(acc, key, mod), else: acc
    end)
  end

  defp region_module?(mod) when is_atom(mod) do
    loaded? =
      try do
        # strictly boolean; avoids {:error, :nofile}
        Code.ensure_loaded?(mod)
      rescue
        _ -> false
      end

    loaded? and
      (function_exported?(mod, :defn, 0) or
         (function_exported?(mod, :key, 0) and
            function_exported?(mod, :path, 0) and
            function_exported?(mod, :colors, 0) and
            function_exported?(mod, :anchor, 0) and
            function_exported?(mod, :tweak, 0)))
  end

  defp region_module?(_), do: false

  defp titlecase(s) do
    s
    |> String.downcase()
    |> String.split(" ", trim: true)
    |> Enum.map(&String.capitalize/1)
    |> Enum.join(" ")
  end

  defp safe_apply(mod, fun, default) do
    try do
      apply(mod, fun, [])
    rescue
      _ -> default
    catch
      _, _ -> default
    end
  end

  defp mask_paths do
    Regex.scan(
      ~r/<path\b[^>]*\bid="region-([^"]+)"[^>]*\bd="([^"]+)"[^>]*>/s,
      @mask_paths
    )
    |> Map.new(fn [_, key, path] -> {String.to_atom(key), normalize_path(path)} end)
  end

  defp normalize_path(path) do
    path
    |> String.replace(~r/\s+/, " ")
    |> String.trim()
  end
end
