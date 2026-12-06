defmodule SymbrellaWeb.CameraPreviewTest do
  use SymbrellaWeb.ConnCase, async: false
  import Phoenix.LiveViewTest

  setup do
    camera = Application.get_env(:brain, Brain.Camera)
    auth = Application.get_env(:symbrella_web, :web_auth)
    on_exit(fn ->
      restore(:brain, Brain.Camera, camera)
      restore(:symbrella_web, :web_auth, auth)
    end)
    Application.put_env(:brain, Brain.Camera, enabled?: true, preview?: true)
    Application.put_env(:symbrella_web, :web_auth, enabled?: false)
    :ok
  end

  test "chat contains left preview pane when explicitly enabled", %{conn: conn} do
    assert {:ok, view, _} = live(conn, "/")
    assert has_element?(view, "#chat-camera-preview")
    assert has_element?(view, "#chat-camera-image")
    assert has_element?(view, "#chat-form")
  end

  test "camera and conversation are sibling panes, with composer inside chat", %{conn: conn} do
    assert {:ok, view, _} = live(conn, "/")
    assert has_element?(view, "#chat-workspace.with-camera > #chat-camera-preview")
    assert has_element?(view, "#chat-workspace.with-camera > #chat-conversation > #messages")
    assert has_element?(view, "#chat-workspace.with-camera > #chat-conversation > #chat-composer #chat-form")
    refute has_element?(view, "#chat-camera-preview #chat-form")
  end

  test "chat retains full workspace when preview disabled", %{conn: conn} do
    Application.put_env(:brain, Brain.Camera, enabled?: false, preview?: false)
    assert {:ok, view, _} = live(conn, "/")
    refute has_element?(view, "#chat-workspace.with-camera")
    refute has_element?(view, "#chat-camera-preview")
    assert has_element?(view, "#chat-conversation > #messages")
    assert has_element?(view, "#chat-conversation > #chat-composer")
  end

  test "routine preview logs are quiet but error responses remain visible" do
    alias SymbrellaWeb.Endpoint
    request = Plug.Test.conn(:get, "/camera/preview.jpg")
    assert Endpoint.request_log_level(request) == false
    assert Endpoint.request_log_level(%{request | status: 200}) == false
    for status <- [401, 403, 404, 503] do
      assert Endpoint.request_log_level(%{request | status: status}) == :warning
    end
    assert Endpoint.request_log_level(Plug.Test.conn(:get, "/")) == :info
  end

  test "camera image route requires authentication when enabled", %{conn: conn} do
    Application.put_env(:symbrella_web, :web_auth,
      enabled?: true, username: "test", password: "long-test-password-1234")
    assert get(conn, "/camera/preview.jpg").status == 401
  end

  test "unauthenticated remote host and forwarded access are denied", %{conn: conn} do
    assert get(%{conn | host: "remote.example"}, "/camera/preview.jpg").status == 403
    local = %{recycle(conn) | host: "localhost"}
    assert local |> put_req_header("x-forwarded-for", "203.0.113.10")
                 |> get("/camera/preview.jpg") |> Map.fetch!(:status) == 403
  end

  defp restore(app, key, nil), do: Application.delete_env(app, key)
  defp restore(app, key, value), do: Application.put_env(app, key, value)
end
