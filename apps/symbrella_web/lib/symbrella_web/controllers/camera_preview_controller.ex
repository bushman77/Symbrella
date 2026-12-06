defmodule SymbrellaWeb.CameraPreviewController do
  @moduledoc false
  use SymbrellaWeb, :controller

  def show(conn, _params) do
    conn =
      conn
      |> put_resp_header("cache-control", "no-store, private")
      |> put_resp_header("x-content-type-options", "nosniff")
      |> put_resp_header("cross-origin-resource-policy", "same-origin")

    cond do
      not allowed?(conn) ->
        send_resp(conn, 403, "")

      not Brain.Camera.preview_enabled?() ->
        send_resp(conn, 404, "")

      true ->
        case Brain.Camera.preview() do
          {:ok, jpeg} ->
            conn |> put_resp_content_type("image/jpeg", nil) |> send_resp(200, jpeg)

          {:error, _} ->
            send_resp(conn, 503, "")
        end
    end
  end

  # WebAuth has already challenged the request when enabled. With development
  # auth disabled, only a direct loopback request may retrieve camera pixels.
  defp allowed?(conn) do
    config = Application.get_env(:symbrella_web, :web_auth, [])

    if Keyword.get(config, :enabled?, false) do
      SymbrellaWeb.Plugs.WebAuth.authorized_session?(get_session(conn))
    else
      peer = get_peer_data(conn).address

      peer in [{127, 0, 0, 1}, {0, 0, 0, 0, 0, 0, 0, 1}] and
        conn.host in ["localhost", "127.0.0.1", "::1", "[::1]"] and
        Enum.all?(["forwarded", "x-forwarded-for", "x-forwarded-host",
                   "x-forwarded-proto"], &(get_req_header(conn, &1) == []))
    end
  end
end
