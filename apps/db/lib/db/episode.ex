defmodule Db.Episode do
  @moduledoc """
  Ecto schema and low-level compatibility persistence for hippocampus episodes.

  Boundary role:
  • Keep schema, changeset, row normalization, and compatibility helpers here.
  • Prefer `Db.Episodes` for higher-level application recall/write workflows.
  • Avoid adding unrelated context queries here unless they are tightly coupled
    to the `episodes` row shape or retained for Brain.Hippocampus compatibility.

  Notes
  -----
  • `embedding` uses `Pgvector.Ecto.Vector`; during cast it becomes a `%Pgvector{}`.
  • We validate that embedding is either a list or `%Pgvector{}` and that its length
    matches `@embedding_dim`.
  • `token_count` is derived from the (possibly updated) `:tokens` field so it stays
    consistent even if callers forget to set it.
  • `si` is a virtual compatibility field for older callers. Persistent rows store
    compact recall fields instead of the full semantic input/slate payload.

  Query helpers
  -------------
  • `knn/2` performs nearest-neighbor search using pgvector cosine distance:
      distance = embedding <-> ^query
      similarity = 1.0 - distance
  """

  use Ecto.Schema
  import Ecto.Changeset
  import Ecto.Query, only: [from: 2]
  require Logger

  # Your repo module is `Db` (not Db.Repo). Alias it to keep Repo.* calls intact.
  alias Db, as: Repo

  @type t :: %__MODULE__{}
  @embedding_dim Application.compile_env(:db, :embedding_dim, 1536)

  schema "episodes" do
    field(:user_id, :binary_id)
    field(:session_id, :string)
    field(:conversation_id, :string)
    field(:source, :string)
    field(:role, :string)
    field(:sentence, :string)
    field(:normalized_text, :string)
    field(:intent, :string)
    field(:confidence, :float)
    field(:tokens, {:array, :string}, default: [])
    field(:token_count, :integer, default: 0)
    field(:winners, :map, default: %{})
    field(:affect, :map, default: %{})
    field(:uncertainty, :float)
    field(:si, :map, virtual: true, default: %{})
    field(:meta, :map, default: %{})
    field(:embedding, Pgvector.Ecto.Vector)
    field(:tags, {:array, :string}, default: [])
    timestamps(type: :naive_datetime_usec)
  end

  @doc """
  Build a changeset for an episode.
  - Ensures `:tokens` is an array of strings (coerces with `to_string/1`).
  - Derives `:token_count` from `:tokens`.
  - Validates `:embedding` length for both list and `%Pgvector{}`.
  - Normalizes virtual `:si` only for compatibility with older callers.
  """
  @spec changeset(t(), map()) :: Ecto.Changeset.t()
  def changeset(ep, attrs) do
    ep
    |> cast(attrs, [
      :user_id,
      :session_id,
      :conversation_id,
      :source,
      :role,
      :sentence,
      :normalized_text,
      :intent,
      :confidence,
      :tokens,
      :token_count,
      :winners,
      :affect,
      :uncertainty,
      :si,
      :meta,
      :tags,
      :embedding
    ])
    |> validate_required([:tokens])
    |> normalize_compact_fields()
    |> normalize_tokens()
    |> normalize_si()
    |> normalize_meta()
    |> normalize_json_field(:winners, %{})
    |> normalize_json_field(:affect, %{})
    |> put_token_count()
    |> put_normalized_text()
    |> validate_embedding_shape()
  end

  # ───────────────────────── Public API (used by Hippocampus) ─────────────────────────

  @doc """
  Insert an episode. Accepts either:
    • `%{si: map(), tokens: [string()], tags: [string()], embedding: list|%Pgvector{}}`, or
    • Hippocampus payload `%{at, slate, meta, norms}` which we adapt.

  Returns `{:ok, %Db.Episode{}} | {:error, Ecto.Changeset.t()}`.
  """
  @spec insert(map()) :: {:ok, t()} | {:error, Ecto.Changeset.t()}
  def insert(%{si: _} = attrs) when is_map(attrs) do
    attrs
    |> normalize_direct_attrs()
    |> then(&changeset(%__MODULE__{}, &1))
    |> Repo.insert()
  end

  def insert(%{slate: slate} = attrs) when is_map(attrs) do
    # Adapt Hippocampus payload → episodes row
    meta = Map.get(attrs, :meta, Map.get(attrs, "meta", %{}))
    si = build_si_from_slate(slate, meta)
    tokens = choose_tokens(attrs, si)
    tags = Map.get(attrs, :tags, Map.get(attrs, "tags", [])) |> ensure_string_list()
    embedding = Map.get(attrs, :embedding)

    base =
      attrs
      |> compact_attrs(si)
      |> Map.merge(%{
        si: si,
        tokens: tokens,
        tags: tags
      })
      |> maybe_put_embedding(embedding)

    base
    |> then(&changeset(%__MODULE__{}, &1))
    |> Repo.insert()
  end

  def insert(other) do
    {:error,
     change(%__MODULE__{}, %{})
     |> add_error(:base, "unsupported episode payload: #{inspect(other)}")}
  end

  @doc """
  "Enqueue" a write. If you don’t have a job runner yet, we just perform a best-effort
  synchronous insert and return `:ok`. This keeps Hippocampus happy without adding infra.
  """
  @spec enqueue_write(map()) :: :ok
  def enqueue_write(attrs) when is_map(attrs) do
    _ = insert(attrs)
    :ok
  end

  # ───────────────────────── Query helpers (KNN) ─────────────────────────

  @doc """
  Nearest-neighbor search by `embedding` using pgvector **cosine** distance.

  ## Options
    * `:k`           – number of neighbors (default 8)
    * `:user_id`     – scope by user (optional)
    * `:tokens_any`  – list of tokens; requires overlap via `tokens && ^list` (optional)
    * `:tags_any`    – list of tags; requires overlap via `tags && ^list` (optional)
    * `:since`       – minimum `inserted_at` (NaiveDateTime) (optional)
  """
  @spec knn([number()] | Pgvector.t(), keyword()) ::
          [
            %{
              id: any(),
              si: map(),
              tags: [String.t()],
              inserted_at: NaiveDateTime.t(),
              distance: float()
            }
          ]
  def knn(embedding, opts \\ []) do
    with {:ok, emb} <- to_pgvector(embedding) do
      k = Keyword.get(opts, :k, 8)
      user_id = Keyword.get(opts, :user_id)
      tokens_any = Keyword.get(opts, :tokens_any)
      tags_any = Keyword.get(opts, :tags_any)
      since = Keyword.get(opts, :since)

      base =
        from(e in __MODULE__,
          where: not is_nil(e.embedding),
          select: %{
            id: e.id,
            si: %{
              "sentence" => e.sentence,
              "normalized_text" => e.normalized_text,
              "intent" => e.intent,
              "confidence" => e.confidence,
              "affect" => e.affect,
              "uncertainty" => e.uncertainty,
              "slate" => %{"winners" => e.winners, "tokens" => e.tokens},
              "meta" => e.meta
            },
            tags: e.tags,
            inserted_at: e.inserted_at,
            distance: fragment("? <-> ?", e.embedding, type(^emb, Pgvector.Ecto.Vector))
          },
          order_by: fragment("? <-> ?", e.embedding, type(^emb, Pgvector.Ecto.Vector)),
          limit: ^k
        )

      scoped =
        base
        |> then(fn q -> if user_id, do: from(e in q, where: e.user_id == ^user_id), else: q end)
        |> then(fn q ->
          if is_list(tokens_any) and tokens_any != [],
            do: from(e in q, where: fragment("? && ?", e.tokens, ^tokens_any)),
            else: q
        end)
        |> then(fn q ->
          if is_list(tags_any) and tags_any != [],
            do: from(e in q, where: fragment("? && ?", e.tags, ^tags_any)),
            else: q
        end)
        |> then(fn q ->
          if match?(%NaiveDateTime{}, since),
            do: from(e in q, where: e.inserted_at >= ^since),
            else: q
        end)

      Repo.all(scoped)
    else
      {:error, reason} ->
        Logger.warning("Db.Episode.knn/2 skipped: #{reason}")
        []
    end
  end

  @type recalled :: %{
          id: any(),
          si: map(),
          tags: [String.t()],
          inserted_at: NaiveDateTime.t(),
          score: float(),
          components: %{jaccard: float(), recency: float()}
        }

  @doc """
  Recall episodes by cue tokens (fast overlap query + recency scoring).

  This is the “human” path: cues → candidate pool → rank by overlap + freshness.

  ## Options
    * `:k`            – return top k (default 8)
    * `:pool`         – candidate pool size before scoring (default 50)
    * `:user_id`      – optional scope by user
    * `:tags_any`     – optional overlap filter on tags
    * `:since`        – optional minimum inserted_at
    * `:half_life_ms` – recency decay half-life (default 24h)
    * `:w_jaccard`    – weight for overlap (default 0.70)
    * `:w_recency`    – weight for freshness (default 0.30)
  """
  @spec recall([String.t()], keyword()) :: [recalled()]
  def recall(tokens, opts \\ []) when is_list(tokens) do
    cue = normalize_token_list(tokens)

    if cue == [] do
      []
    else
      k = Keyword.get(opts, :k, 8)
      pool = Keyword.get(opts, :pool, 50)
      user_id = Keyword.get(opts, :user_id)
      tags_any = Keyword.get(opts, :tags_any)
      since = Keyword.get(opts, :since)
      half_life_ms = Keyword.get(opts, :half_life_ms, 86_400_000)
      wj = Keyword.get(opts, :w_jaccard, 0.70)
      wr = Keyword.get(opts, :w_recency, 0.30)

      base =
        from(e in __MODULE__,
          where: fragment("? && ?", e.tokens, ^cue),
          select: %{
            id: e.id,
            si: %{
              "sentence" => e.sentence,
              "normalized_text" => e.normalized_text,
              "intent" => e.intent,
              "confidence" => e.confidence,
              "affect" => e.affect,
              "uncertainty" => e.uncertainty,
              "slate" => %{"winners" => e.winners, "tokens" => e.tokens},
              "meta" => e.meta
            },
            tags: e.tags,
            inserted_at: e.inserted_at,
            tokens: e.tokens
          },
          order_by: [desc: e.inserted_at],
          limit: ^pool
        )

      scoped =
        base
        |> then(fn q -> if user_id, do: from(e in q, where: e.user_id == ^user_id), else: q end)
        |> then(fn q ->
          if is_list(tags_any) and tags_any != [],
            do: from(e in q, where: fragment("? && ?", e.tags, ^ensure_string_list(tags_any))),
            else: q
        end)
        |> then(fn q ->
          if match?(%NaiveDateTime{}, since),
            do: from(e in q, where: e.inserted_at >= ^since),
            else: q
        end)

      now = NaiveDateTime.utc_now()

      scoped
      |> Repo.all()
      |> Enum.map(fn row ->
        j = jaccard(row.tokens || [], cue)
        r = recency(now, row.inserted_at, half_life_ms)
        s = wj * j + wr * r

        %{
          id: row.id,
          si: row.si,
          tags: row.tags || [],
          inserted_at: row.inserted_at,
          score: s,
          components: %{jaccard: j, recency: r}
        }
      end)
      |> Enum.sort_by(& &1.score, :desc)
      |> Enum.take(k)
    end
  end

  defp normalize_token_list(list) when is_list(list) do
    list
    |> Enum.map(&to_string/1)
    |> Enum.map(&String.trim/1)
    |> Enum.reject(&(&1 == ""))
    |> Enum.map(&String.downcase/1)
    |> Enum.uniq()
  end

  defp recency(now, inserted_at, half_life_ms) do
    age_ms = max(0, NaiveDateTime.diff(now, inserted_at, :millisecond))
    :math.exp(-age_ms / max(1.0, half_life_ms * 1.0))
  end

  defp jaccard(a, b) do
    sa = MapSet.new(Enum.map(a, &String.downcase(to_string(&1))))
    sb = MapSet.new(Enum.map(b, &String.downcase(to_string(&1))))
    inter = MapSet.size(MapSet.intersection(sa, sb))
    union = MapSet.size(MapSet.union(sa, sb))
    if union == 0, do: 0.0, else: inter / union
  end

  # ───────────────────────── Changeset helpers ─────────────────────────

  defp normalize_compact_fields(changeset) do
    changeset
    |> stringify_field(:session_id)
    |> stringify_field(:conversation_id)
    |> stringify_field(:source)
    |> stringify_field(:role)
    |> stringify_field(:sentence)
    |> stringify_field(:normalized_text)
    |> stringify_field(:intent)
  end

  defp stringify_field(changeset, field) do
    case get_change(changeset, field) do
      nil ->
        changeset

      value ->
        value =
          value
          |> to_string()
          |> String.trim()

        if value == "",
          do: put_change(changeset, field, nil),
          else: put_change(changeset, field, value)
    end
  end

  defp normalize_tokens(changeset) do
    case get_change(changeset, :tokens) do
      nil ->
        changeset

      list when is_list(list) ->
        put_change(changeset, :tokens, Enum.map(list, &to_string/1))

      other ->
        add_error(changeset, :tokens, "must be a list of strings, got: #{inspect(other)}")
    end
  end

  defp normalize_si(changeset) do
    case get_change(changeset, :si) do
      nil ->
        changeset

      %{} = si ->
        put_change(changeset, :si, to_plain_map(si))

      other ->
        add_error(changeset, :si, "must be a map, got: #{inspect(other)}")
    end
  end

  defp normalize_meta(changeset) do
    case get_change(changeset, :meta) do
      nil ->
        changeset

      %{} = meta ->
        put_change(changeset, :meta, to_plain_map(meta))

      other ->
        add_error(changeset, :meta, "must be a map, got: #{inspect(other)}")
    end
  end

  defp normalize_json_field(changeset, field, default) do
    case get_change(changeset, field, get_field(changeset, field)) do
      nil ->
        put_change(changeset, field, default)

      value when is_map(value) or is_list(value) ->
        put_change(changeset, field, to_plain_map(value))

      other ->
        add_error(changeset, field, "must be a JSON map/list, got: #{inspect(other)}")
    end
  end

  defp put_token_count(changeset) do
    tokens = get_field(changeset, :tokens) || []
    put_change(changeset, :token_count, length(tokens))
  end

  defp put_normalized_text(changeset) do
    existing = get_field(changeset, :normalized_text)
    sentence = get_field(changeset, :sentence)

    cond do
      is_binary(existing) and existing != "" ->
        changeset

      is_binary(sentence) and sentence != "" ->
        put_change(changeset, :normalized_text, normalize_text(sentence))

      true ->
        changeset
    end
  end

  defp validate_embedding_shape(changeset) do
    val = get_change(changeset, :embedding, get_field(changeset, :embedding))

    cond do
      is_nil(val) ->
        changeset

      match?(%Pgvector{}, val) ->
        case Pgvector.to_list(val) do
          list when is_list(list) and length(list) == @embedding_dim ->
            changeset

          list when is_list(list) ->
            add_error(
              changeset,
              :embedding,
              "embedding length must be #{@embedding_dim} (got #{length(list)})"
            )

          _ ->
            add_error(changeset, :embedding, "invalid pgvector value")
        end

      is_list(val) ->
        if length(val) == @embedding_dim do
          changeset
        else
          add_error(
            changeset,
            :embedding,
            "embedding length must be #{@embedding_dim} (got #{length(val)})"
          )
        end

      true ->
        add_error(changeset, :embedding, "embedding must be a list of floats or a %Pgvector{}")
    end
  end

  # ───────────────────────── Normalizers & builders ─────────────────────────

  defp normalize_direct_attrs(attrs) do
    si = Map.get(attrs, :si) || Map.get(attrs, "si") || %{}
    compact = compact_attrs(attrs, si)

    compact
    |> Map.merge(%{
      si: Map.get(attrs, :si) || Map.get(attrs, "si") || %{},
      tokens: attrs |> Map.get(:tokens, Map.get(attrs, "tokens", [])) |> ensure_string_list(),
      tags: attrs |> Map.get(:tags, Map.get(attrs, "tags", [])) |> ensure_string_list()
    })
    |> maybe_put_embedding(Map.get(attrs, :embedding, Map.get(attrs, "embedding")))
  end

  defp maybe_put_embedding(map, nil), do: map
  defp maybe_put_embedding(map, %Pgvector{} = v), do: Map.put(map, :embedding, v)

  defp maybe_put_embedding(map, list) when is_list(list),
    do: Map.put(map, :embedding, Pgvector.new(list))

  defp maybe_put_embedding(map, _), do: map

  defp ensure_string_list(v) when is_list(v), do: Enum.map(v, &to_string/1)
  defp ensure_string_list(_), do: []

  defp build_si_from_slate(slate, meta) do
    %{
      "slate" => %{
        "winners" => compact_winners(map_get_any(slate, :winners)),
        "tokens" => compact_slate_tokens(map_get_any(slate, :tokens))
      },
      "meta" => compact_meta(meta || %{})
    }
  end

  defp compact_attrs(attrs, si) do
    meta = Map.get(attrs, :meta) || Map.get(attrs, "meta") || si_map_get(si, :meta, %{})
    slate = Map.get(attrs, :slate) || Map.get(attrs, "slate") || si_map_get(si, :slate, %{})

    sentence =
      first_present([
        map_get_any(attrs, :sentence),
        map_get_any(si, :sentence),
        map_get_any(meta, :sentence)
      ])

    intent =
      first_present([
        map_get_any(attrs, :intent),
        map_get_any(si, :intent),
        map_get_any(meta, :intent)
      ])

    confidence =
      first_number([
        map_get_any(attrs, :confidence),
        map_get_any(si, :confidence),
        map_get_any(meta, :confidence)
      ])

    %{
      user_id: map_get_any(attrs, :user_id),
      session_id:
        first_present([
          map_get_any(attrs, :session_id),
          map_get_any(si, :session_id),
          map_get_any(meta, :session_id)
        ]),
      conversation_id:
        first_present([
          map_get_any(attrs, :conversation_id),
          map_get_any(si, :conversation_id),
          map_get_any(meta, :conversation_id)
        ]),
      source:
        first_present([
          map_get_any(attrs, :source),
          map_get_any(si, :source),
          map_get_any(meta, :source)
        ]),
      role:
        first_present([
          map_get_any(attrs, :role),
          map_get_any(si, :role),
          map_get_any(meta, :role)
        ]),
      sentence: sentence,
      normalized_text:
        first_present([map_get_any(attrs, :normalized_text), normalize_text(sentence)]),
      intent: intent || "unknown",
      confidence: confidence,
      winners: compact_winners(map_get_any(attrs, :winners) || map_get_any(slate, :winners)),
      affect:
        map_get_any(attrs, :affect) ||
          map_get_any(si, :emotion) ||
          map_get_any(meta, :emotion) ||
          %{},
      uncertainty:
        first_number([
          map_get_any(attrs, :uncertainty),
          map_get_any(si, :uncertainty),
          map_get_any(meta, :uncertainty)
        ]),
      meta: compact_meta(meta)
    }
  end

  defp compact_meta(meta) when is_map(meta) do
    meta
    |> Map.take([
      :kind,
      "kind",
      :key,
      "key",
      :value,
      "value",
      :subject,
      "subject",
      # Compact typed observation fields; never include arbitrary chat metadata.
      :owner,
      "owner",
      :entity,
      "entity",
      :entity_key,
      "entity_key",
      :relation,
      "relation",
      :status,
      "status",
      :event_version,
      "event_version",
      :source_frame,
      "source_frame",
      :frame_confidence,
      "frame_confidence",
      :participants,
      "participants",
      :object_key,
      "object_key",
      :object,
      "object",
      :position,
      "position",
      :location,
      "location",
      # Bounded provenance for owner-scoped containment recollection.
      :report_schema,
      "report_schema",
      :subject_surface,
      "subject_surface",
      :source_turn_sha256,
      "source_turn_sha256",
      :session_id,
      "session_id",
      :provenance,
      "provenance",
      :self?,
      "self?",
      :autobiographical?,
      "autobiographical?",
      :response_tone,
      "response_tone",
      :response_meta,
      "response_meta"
    ])
  end

  defp compact_meta(_), do: %{}

  defp compact_winners(%{"items" => items}) when is_list(items),
    do: %{"items" => compact_winner_items(items)}

  defp compact_winners(%{items: items}) when is_list(items),
    do: %{"items" => compact_winner_items(items)}

  defp compact_winners(list) when is_list(list), do: %{"items" => compact_winner_items(list)}

  defp compact_winners(%{} = map),
    do: map |> Map.get("items", Map.get(map, :items, [])) |> compact_winners()

  defp compact_winners(_), do: %{}

  defp compact_winner_items(items) do
    items
    |> Enum.take(12)
    |> Enum.map(&compact_winner/1)
    |> Enum.reject(&(&1 == %{}))
  end

  defp compact_winner(%{} = winner) do
    id = map_get_any(winner, :id)
    {norm_from_id, pos_from_id} = parse_winner_id(id)

    %{}
    |> maybe_put_json("id", id)
    |> maybe_put_json("norm", map_get_any(winner, :norm) || norm_from_id)
    |> maybe_put_json("lemma", map_get_any(winner, :lemma))
    |> maybe_put_json(
      "pos",
      map_get_any(winner, :pos) || map_get_any(winner, :subpos) || pos_from_id
    )
    |> maybe_put_json("score", first_number([map_get_any(winner, :score)]))
    |> maybe_put_json("margin", first_number([map_get_any(winner, :margin)]))
    |> maybe_put_json("token_index", map_get_any(winner, :token_index))
  end

  defp compact_winner(value) when is_binary(value), do: %{"norm" => value}
  defp compact_winner(_), do: %{}

  defp compact_slate_tokens(tokens) when is_list(tokens) do
    tokens
    |> Enum.take(32)
    |> Enum.map(fn
      token when is_binary(token) ->
        token

      %{} = token ->
        first_present([
          map_get_any(token, :norm),
          map_get_any(token, :phrase),
          map_get_any(token, :lemma)
        ])

      token ->
        to_string(token)
    end)
    |> Enum.reject(&is_nil/1)
  end

  defp compact_slate_tokens(_), do: []

  defp parse_winner_id(id) when is_binary(id) do
    case String.split(id, "|", parts: 3) do
      [norm, pos, _] -> {norm, pos}
      [norm, pos] -> {norm, pos}
      [norm] -> {norm, nil}
    end
  end

  defp parse_winner_id(_), do: {nil, nil}

  defp maybe_put_json(map, _key, nil), do: map
  defp maybe_put_json(map, _key, ""), do: map
  defp maybe_put_json(map, key, value), do: Map.put(map, key, value)

  defp choose_tokens(attrs, si) do
    cond do
      is_list(attrs[:norms]) ->
        ensure_string_list(attrs[:norms])

      is_list(Map.get(attrs, "norms")) ->
        ensure_string_list(Map.get(attrs, "norms"))

      tokens = get_in(si, ["slate", "tokens"]) ->
        ensure_string_list(tokens)

      true ->
        []
    end
  end

  defp map_get_any(map, key) when is_map(map) and is_atom(key) do
    Map.get(map, key) || Map.get(map, Atom.to_string(key))
  end

  defp map_get_any(_, _), do: nil

  defp si_map_get(map, key, default) when is_map(map) and is_atom(key) do
    map_get_any(map, key) || default
  end

  defp si_map_get(_, _, default), do: default

  defp first_present(values) when is_list(values) do
    Enum.find_value(values, fn
      nil ->
        nil

      value when is_binary(value) ->
        value = String.trim(value)
        if value == "", do: nil, else: value

      value ->
        value
        |> to_string()
        |> String.trim()
        |> case do
          "" -> nil
          text -> text
        end
    end)
  end

  defp first_number(values) when is_list(values) do
    Enum.find_value(values, fn
      value when is_number(value) -> value * 1.0
      _ -> nil
    end)
  end

  defp normalize_text(nil), do: nil

  defp normalize_text(value) do
    value
    |> to_string()
    |> String.downcase()
    |> String.replace(~r/\s+/u, " ")
    |> String.trim()
    |> case do
      "" -> nil
      text -> text
    end
  end

  # Core recursive converter: Handles structs, maps, lists, MapSets, and tuples.
  defp to_plain_map(%MapSet{} = set), do: Enum.to_list(set)

  defp to_plain_map(%{__struct__: _} = struct) do
    struct
    |> Map.from_struct()
    |> Map.delete(:__meta__)
    |> Map.new(fn {k, v} -> {k, to_plain_map(v)} end)
    |> convert_non_json_types()
  end

  defp to_plain_map(tuple) when is_tuple(tuple),
    do: tuple |> Tuple.to_list() |> Enum.map(&to_plain_map/1)

  defp to_plain_map(map) when is_map(map), do: Map.new(map, fn {k, v} -> {k, to_plain_map(v)} end)
  defp to_plain_map(list) when is_list(list), do: Enum.map(list, &to_plain_map/1)
  defp to_plain_map(value), do: value

  # Specialized handling for known non-JSON nests in si (e.g., activation_summary, trace)
  defp convert_non_json_types(map) when is_map(map) do
    map
    |> Map.update(:activation_summary, %{}, fn summary ->
      Map.update(summary, :db_hits, [], fn hits -> to_plain_map(hits) end)
    end)
    |> Map.update(:trace, [], fn trace -> Enum.map(trace, &to_plain_map/1) end)
    |> Map.update(:active_cells, [], fn cells -> Enum.map(cells, &to_plain_map/1) end)
  end

  defp convert_non_json_types(value), do: value

  # ───────────────────────── Utilities ─────────────────────────

  defp to_pgvector(%Pgvector{} = v), do: {:ok, v}
  defp to_pgvector(list) when is_list(list), do: {:ok, Pgvector.new(list)}
  defp to_pgvector(other), do: {:error, "invalid embedding param: #{inspect(other)}"}

  @doc """
  Fetch most recent episodes (newest first).

  Used by Brain.Hippocampus to warm its in-memory window after reboot.
  """
  @spec recent(pos_integer()) :: [t()]
  def recent(limit \\ 200) when is_integer(limit) and limit > 0 do
    import Ecto.Query, only: [from: 2]

    from(e in __MODULE__,
      order_by: [desc: e.inserted_at],
      limit: ^limit
    )
    |> Db.all()
    |> Enum.map(&put_compact_si/1)
  end

  @doc """
  Retrieve the newest durable user fact by its exact key without an episode
  recency cutoff. Self/autobiographical episodes are intentionally excluded.
  """
  @spec latest_user_fact(atom() | String.t()) :: term() | nil
  def latest_user_fact(key) when is_atom(key) or is_binary(key) do
    normalized_key = key |> to_string() |> String.downcase() |> String.trim()

    from(e in __MODULE__,
      where: fragment("? ->> 'key' = ?", e.meta, ^normalized_key),
      where: fragment("? ->> 'kind' = 'fact'", e.meta),
      where: fragment("coalesce(? ->> 'subject', 'user') = 'user'", e.meta),
      order_by: [desc: e.inserted_at, desc: e.id],
      limit: 1,
      select: e.meta
    )
    |> Repo.one()
    |> case do
      %{"value" => value} -> value
      %{value: value} -> value
      _ -> nil
    end
  end

  @doc """
  Return the latest persisted user-reported spatial episode by stable owner and
  exact object key. No session filter or warm-window recency cutoff applies.
  Reports are never returned from the verified user-fact lookup.
  """
  @spec latest_user_spatial(String.t(), String.t()) :: map() | nil
  def latest_user_spatial(owner, key)
      when is_binary(owner) and is_binary(key) and byte_size(owner) > 0 and byte_size(key) > 0 do
    user_spatial_history(owner, key, 1) |> List.first()
  end

  def latest_user_spatial(_, _), do: nil

  @doc "Bounded owner-scoped spatial reports, newest first; not verified facts."
  def user_spatial_history(owner, key, limit)
      when is_binary(owner) and is_binary(key) and byte_size(owner) > 0 and
           byte_size(key) > 0 and is_integer(limit) and limit > 0 do
    normalized = key |> String.downcase() |> String.trim()
    limit = min(limit, 30)

    from(e in __MODULE__,
      where: fragment("? ->> 'kind' = 'user_reported_spatial'", e.meta),
      where: fragment("? ->> 'owner' = ?", e.meta, ^owner),
      where: fragment("? ->> 'object_key' = ?", e.meta, ^normalized),
      where: fragment("? ->> 'subject' = 'user'", e.meta),
      order_by: [desc: e.inserted_at, desc: e.id],
      limit: ^limit,
      select: {e.id, e.sentence, e.meta}
    )
    |> Repo.all()
    |> Enum.map(&normalize_spatial_report/1)
  end

  def user_spatial_history(_, _, _), do: []

  defp normalize_spatial_report({id, sentence,
         %{"object" => object, "position" => position, "location" => location} = meta})
       when is_binary(object) and is_binary(position) and is_binary(location) do
    report = %{object: object, position: position, location: location,
      provenance: :user_reported, session_id: Map.get(meta, "session_id")}

    if Map.get(meta, "report_schema") == "bounded_containment_v1" do
      Map.merge(report, %{
        report_schema: :bounded_containment_v1,
        episode_id: id,
        original_sentence: sentence,
        source_turn_sha256: Map.get(meta, "source_turn_sha256"),
        subject_surface: Map.get(meta, "subject_surface")
      })
    else
      report
    end
  end

  defp normalize_spatial_report(_), do: nil


  @doc """
  Exact latest event lookup, scoped by stable owner, entity, and relation.
  Both assertions and retractions are returned; a retraction must suppress
  older values. This deliberately cannot treat the stored episode as an
  independently verified fact.
  """
  @spec latest_user_event(String.t(), String.t(), String.t()) :: map() | nil
  def latest_user_event(owner, entity_key, relation)
      when is_binary(owner) and is_binary(entity_key) and is_binary(relation) do
    from(e in __MODULE__,
      where: fragment("? ->> 'kind' = 'user_reported_event'", e.meta),
      where: fragment("? ->> 'subject' = 'user'", e.meta),
      where: fragment("? ->> 'owner' = ?", e.meta, ^owner),
      where: fragment("? ->> 'entity_key' = ?", e.meta, ^entity_key),
      where: fragment("? ->> 'relation' = ?", e.meta, ^relation),
      order_by: [desc: e.inserted_at, desc: e.id],
      limit: 1,
      select: %{id: e.id, sentence: e.sentence, meta: e.meta, inserted_at: e.inserted_at}
    )
    |> Repo.one()
    |> normalize_user_event()
  end

  def latest_user_event(_, _, _), do: nil

  @doc """
  Reverse lookup over *current* owner-scoped spatial events. The newest
  event per entity wins even if a later report moved or retracted it.
  Return nil on multiple matching actors instead of guessing.
  A bounded recent-event window limits broad memory scans.
  """
  @spec spatial_actor(String.t(), String.t(), String.t(), String.t()) :: map() | nil
  def spatial_actor(owner, predicate, position, location)
      when is_binary(owner) and is_binary(predicate) and
           is_binary(position) and is_binary(location) do
    events =
      from(e in __MODULE__,
        where: fragment("? ->> 'kind' = 'user_reported_event'", e.meta),
        where: fragment("? ->> 'subject' = 'user'", e.meta),
        where: fragment("? ->> 'owner' = ?", e.meta, ^owner),
        where: fragment("? ->> 'relation' = 'spatial_state'", e.meta),
        order_by: [desc: e.inserted_at, desc: e.id],
        limit: 40,
        select: %{id: e.id, sentence: e.sentence, meta: e.meta, inserted_at: e.inserted_at}
      )
      |> Repo.all()
      |> Enum.uniq_by(&get_in(&1, [:meta, "entity_key"]))
      |> Enum.map(&normalize_user_event/1)
      |> Enum.filter(fn
        %{status: "asserted", value: ^location,
          participants: %{"predicate" => ^predicate, "position" => ^position}} -> true
        _ -> false
      end)

    case events do
      [one] -> one
      _ -> nil
    end
  end

  def spatial_actor(_, _, _, _), do: nil

  @doc """
  Reverse participant lookup for a finite-present SVO event, matching the
  stored surface predicate and patient. A newer event for the same actor and
  canonical verb supersedes its old patient, including a retraction.

  Multiple current actors satisfying the exact query are ambiguous; return
  nil instead of choosing the most recently inserted speaker. Owner scoped.
  """
  @spec action_actor(String.t(), String.t(), String.t()) :: map() | nil
  def action_actor(owner, surface_predicate, patient)
      when is_binary(owner) and is_binary(surface_predicate) and is_binary(patient) do
    events =
      from(e in __MODULE__,
        where: fragment("? ->> 'kind' = 'user_reported_event'", e.meta),
        where: fragment("? ->> 'subject' = 'user'", e.meta),
        where: fragment("? ->> 'owner' = ?", e.meta, ^owner),
        where: fragment("left(? ->> 'relation', 5) = 'verb_'", e.meta),
        order_by: [desc: e.inserted_at, desc: e.id],
        limit: 100,
        select: %{id: e.id, sentence: e.sentence, meta: e.meta, inserted_at: e.inserted_at}
      )
      |> Repo.all()
      |> Enum.uniq_by(fn row ->
        {get_in(row, [:meta, "entity_key"]), get_in(row, [:meta, "relation"])}
      end)
      |> Enum.map(&normalize_user_event/1)
      |> Enum.filter(fn
        %{status: "asserted", value: ^patient,
          participants: %{"actor" => actor, "patient" => ^patient,
                          "surface_predicate" => ^surface_predicate,
                          "tense" => tense}}
        when is_binary(actor) and tense in ["present", "past"] -> true
        _ -> false
      end)

    case events do
      [one] -> one
      _ -> nil
    end
  end

  def action_actor(_, _, _), do: nil

  @doc """
  Return the only current, validated participant action for one actor, or nil.
  This is deliberately not a "latest action" guess: simultaneous different
  current predicates are ambiguous for an open-ended activity question.
  """
  @spec unique_action(String.t(), String.t()) :: map() | nil
  def unique_action(owner, entity_key)
      when is_binary(owner) and is_binary(entity_key) do
    current =
      from(e in __MODULE__,
        where: fragment("? ->> 'kind' = 'user_reported_event'", e.meta),
        where: fragment("? ->> 'subject' = 'user'", e.meta),
        where: fragment("? ->> 'owner' = ?", e.meta, ^owner),
        where: fragment("? ->> 'entity_key' = ?", e.meta, ^entity_key),
        where: fragment("left(? ->> 'relation', 5) = 'verb_'", e.meta),
        order_by: [desc: e.inserted_at, desc: e.id],
        limit: 100,
        select: %{id: e.id, sentence: e.sentence, meta: e.meta, inserted_at: e.inserted_at}
      )
      |> Repo.all()
      |> Enum.uniq_by(&get_in(&1, [:meta, "relation"]))
      |> Enum.map(&normalize_user_event/1)
      |> Enum.filter(fn
        %{status: "asserted", relation: "verb_" <> lemma, value: patient,
          participants: %{"predicate" => stored_lemma, "patient" => stored_patient,
                          "tense" => tense}}
        when tense in ["present", "past"] ->
          lemma == stored_lemma and patient == stored_patient

        _ -> false
      end)

    case current do
      [one] -> one
      _ -> nil
    end
  end

  def unique_action(_, _), do: nil

  @doc "Newest owner-scoped events for one entity, including superseded values."
  @spec user_event_history(String.t(), String.t(), pos_integer()) :: [map()]
  def user_event_history(owner, entity_key, limit)
      when is_binary(owner) and is_binary(entity_key) and is_integer(limit) and limit > 0 do
    from(e in __MODULE__,
      where: fragment("? ->> 'kind' = 'user_reported_event'", e.meta),
      where: fragment("? ->> 'subject' = 'user'", e.meta),
      where: fragment("? ->> 'owner' = ?", e.meta, ^owner),
      where: fragment("? ->> 'entity_key' = ?", e.meta, ^entity_key),
      order_by: [desc: e.inserted_at, desc: e.id],
      limit: ^min(limit, 30),
      select: %{id: e.id, sentence: e.sentence, meta: e.meta, inserted_at: e.inserted_at}
    )
    |> Repo.all()
    |> Enum.map(&normalize_user_event/1)
    |> Enum.reject(&is_nil/1)
  end

  def user_event_history(_, _, _), do: []

  defp normalize_user_event(%{id: id, sentence: sentence, meta: %{"entity" => entity, "relation" => relation,
      "value" => value, "status" => status} = meta, inserted_at: recorded_at})
      when is_binary(entity) and is_binary(relation) and is_binary(value) and
             status in ["asserted", "retracted"] do
    %{id: id, entity: entity, relation: relation, value: value,
      status: status, recorded_at: recorded_at, sentence: sentence,
      source_frame: Map.get(meta, "source_frame"),
      participants: Map.get(meta, "participants"),
      entity_key: Map.get(meta, "entity_key"),
      provenance: :user_reported, session_id: Map.get(meta, "session_id")}
  end

  defp normalize_user_event(_), do: nil

  @doc """
  Fetch all persisted episodes, newest first.
  """
  @spec list_all() :: [t()]
  def list_all do
    import Ecto.Query, only: [from: 2]

    from(e in __MODULE__,
      order_by: [desc: e.inserted_at]
    )
    |> Db.all()
    |> Enum.map(&put_compact_si/1)
  end

  @doc """
  Return one bounded page of episodes and whether another page exists.
  Sorting by both timestamp and ID keeps pagination deterministic.
  """
  @spec list_page(pos_integer(), pos_integer()) :: {[t()], boolean()}
  def list_page(page \\ 1, per_page \\ 50)

  def list_page(page, per_page)
      when is_integer(page) and page > 0 and is_integer(per_page) and per_page > 0 do
    import Ecto.Query, only: [from: 2]

    limit = min(per_page, 100)
    offset = (page - 1) * limit

    rows =
      from(e in __MODULE__,
        order_by: [desc: e.inserted_at, desc: e.id],
        limit: ^(limit + 1),
        offset: ^offset
      )
      |> Db.all()

    {Enum.take(rows, limit) |> Enum.map(&put_compact_si/1), length(rows) > limit}
  end

  def list_page(_, _), do: list_page(1, 50)

  defp put_compact_si(%__MODULE__{} = episode) do
    %{
      episode
      | si: %{
          "sentence" => episode.sentence,
          "normalized_text" => episode.normalized_text,
          "intent" => episode.intent,
          "confidence" => episode.confidence,
          "affect" => episode.affect || %{},
          "uncertainty" => episode.uncertainty,
          "slate" => %{
            "winners" => episode.winners || %{},
            "tokens" => episode.tokens || []
          },
          "meta" => episode.meta || %{}
        }
    }
  end

  @spec insert_row(map()) :: {:ok, integer()} | {:error, term()}
  def insert_row(%{} = row) do
    now = NaiveDateTime.utc_now() |> NaiveDateTime.truncate(:second)

    row =
      row
      |> Map.put_new(:inserted_at, now)
      |> Map.put_new(:updated_at, now)

    try do
      {n, _} = Db.insert_all("episodes", [row], on_conflict: :nothing)
      {:ok, n}
    rescue
      e -> {:error, e}
    end
  end
end
