defmodule Desktop.Backend.JsonTest do
  use ExUnit.Case, async: false

  alias Desktop.Backend.Json
  alias Desktop.Bridge.Transport

  setup do
    previous = Application.get_env(:desktop, :backend, :auto)
    Application.put_env(:desktop, :backend, :json)
    System.put_env("BRIDGE_PORT", "0")
    Transport.ensure_started()

    on_exit(fn ->
      Application.put_env(:desktop, :backend, previous)
    end)

    :ok
  end

  test "capabilities" do
    caps = Json.capabilities()
    assert caps.content == :native
    assert caps.menu == :native
  end

  test "T-JSN: locale via bridge RPC only" do
    assert Json.locale() == "en"
  end

  test "T-JSN: os_description via bridge RPC" do
    assert Json.os_description() == ~c"Mock OS"
    assert Desktop.Platform.System.os_description() == "Mock OS"
  end

  test "T-JSN: custom_event via bridge RPC" do
    assert :ok = Json.custom_event(:share, ["/tmp/file"])
    assert :ok = Desktop.Platform.System.custom_event(:restart, [])
  end

  test "T-JSN: content reload via bridge RPC" do
    wx = Transport.ensure_started()
    {:ok, _frame, webview} = Json.open(wx: wx, title: "t", size: {200, 200}, icon: nil)

    assert :ok = Json.reload(webview)
    assert :ok = Desktop.Platform.Content.reload(webview)
    assert :ok = Desktop.Platform.Content.reload(nil)
  end

  test "T-JSN: new frame handle shape" do
    wx = Transport.ensure_started()

    {:ok, frame, webview} =
      Json.open(wx: wx, title: "test", size: {400, 300}, icon: nil)

    assert frame[:type] == :wxFrame
    assert is_integer(frame[:id])
    assert webview[:type] == :wxWebView
  end

  test "T-JSN: connect returns ok" do
    wx = Transport.ensure_started()
    {:ok, frame, _} = Json.open(wx: wx, title: "t", size: {200, 200}, icon: nil)

    assert :ok = Json.connect(frame, :close_window, fn _, _ -> :ok end)
  end

  test "T-JSN: loadURL via content_show" do
    wx = Transport.ensure_started()
    {:ok, frame, webview} = Json.open(wx: wx, title: "t", size: {200, 200}, icon: nil)

    assert :ok = Json.content_show(webview, frame, "http://localhost:4000", false)
  end

  test "T-JSN: open_external_url sends URL as a JSON string" do
    transport = Transport.ensure_started()
    :erlang.trace(transport, true, [:receive])

    on_exit(fn ->
      if Process.alive?(transport) do
        :erlang.trace(transport, false, [:receive])
      end
    end)

    url = "https://example.test/deeplink?target=diode%3A%2F%2Fzone.diode"

    assert :ok = Json.open_external_url(url)

    assert_receive {:trace, ^transport, :receive, {:"$gen_call", _, {:bridge_call, _ref, json}}},
                   1_000

    assert Jason.decode!(json) == [":wx_misc", ":launchDefaultBrowser", [url]]

    assert :ok = Json.open_external_url(String.to_charlist(url))

    assert_receive {:trace, ^transport, :receive,
                    {:"$gen_call", _, {:bridge_call, _ref, json_from_charlist}}},
                   1_000

    assert Jason.decode!(json_from_charlist) == [":wx_misc", ":launchDefaultBrowser", [url]]

    assert :ok = Desktop.Platform.System.open_external_url(String.to_charlist(url))

    assert_receive {:trace, ^transport, :receive,
                    {:"$gen_call", _, {:bridge_call, _ref, json_via_platform}}},
                   1_000

    assert Jason.decode!(json_via_platform) == [":wx_misc", ":launchDefaultBrowser", [url]]
  end
end
