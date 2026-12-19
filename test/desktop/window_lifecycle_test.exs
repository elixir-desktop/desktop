defmodule Desktop.WindowLifecycleTest do
  use Desktop.Test.DesktopCase, async: true

  alias Desktop.Window

  test "T-WIN-01: prepare_url appends auth key" do
    expected = "/some/?k=" <> Desktop.Auth.login_key()
    assert Window.prepare_url("/some/") == expected
  end

  test "T-WIN-02: hide and set_title with nil frame" do
    ui = minimal_window(frame: nil)

    with_backend(:browser, fn ->
      assert {:noreply, ^ui} = Window.handle_cast(:hide, ui)
      assert {:noreply, _} = Window.handle_cast({:set_title, "New"}, ui)
    end)
  end

  test "T-WIN-03: close_window branches" do
    with_backend(:browser, fn ->
      ui_hide = minimal_window(frame: fake_frame(), on_close: :hide)
      assert {:noreply, ^ui_hide} = Window.handle_cast(:close_window, ui_hide)

      ui_tray =
        minimal_window(frame: fake_frame(), taskbar: self(), on_close: :quit)

      assert {:noreply, ^ui_tray} = Window.handle_cast(:close_window, ui_tray)
    end)
  end

  describe "T-WIN-04 wx integration" do
    use Desktop.Test.WxCase

    @moduletag timeout: 10_000

    test "start_link and close_window cast keeps process alive" do
      name = :"window_test_#{System.unique_integer([:positive])}"

      {:ok, pid} =
        Window.start_link(
          app: :desktop,
          id: name,
          title: "Lifecycle",
          size: {400, 300},
          hidden: true
        )

      assert Process.alive?(pid)
      GenServer.cast(pid, :close_window)
      Process.sleep(200)
      assert Process.alive?(pid)
      GenServer.stop(pid)
    end
  end
end

defmodule Desktop.WindowHiddenAndFirstShowTest do
  use ExUnit.Case, async: false

  import Desktop.Test.DesktopCase

  alias Desktop.Window

  defmodule RecordingBackend do
    def capabilities do
      %{window: true, content: :native, notification: :native, menu: :none, taskbar: false}
    end

    def init_env, do: {nil, nil}
    def subscribe_events, do: :ok
    def set_env(_env), do: :ok
    def default_icon, do: {:ok, nil}

    def open(opts) do
      notify({:open, opts})
      {:ok, :fake_frame, :fake_webview}
    end

    def connect(_frame, _event, _fun), do: :ok
    def on_crash_destroy(_frame), do: :ok
    def new_menubar, do: nil
    def update_apple_menu(_title, _frame, _menubar), do: :ok

    def content_show(webview, frame, url, only_open) do
      notify({:content_show, webview, frame, url, only_open})
      :ok
    end

    defp notify(msg) do
      if pid = Application.get_env(:desktop, :recording_backend_pid) do
        send(pid, msg)
      end
    end
  end

  setup do
    previous_backend = Application.get_env(:desktop, :backend, :auto)
    Application.put_env(:desktop, :backend, RecordingBackend)
    Application.put_env(:desktop, :recording_backend_pid, self())

    on_exit(fn ->
      Application.put_env(:desktop, :backend, previous_backend)
      Application.delete_env(:desktop, :recording_backend_pid)
    end)

    :ok
  end

  test "first show with nil url passes only_open: false and subsequent show passes true" do
    ui =
      minimal_window(
        frame: :fake_frame,
        webview: :fake_webview,
        home_url: "http://localhost/home",
        last_url: nil
      )

    {:noreply, ui2} = Window.handle_cast({:show, nil}, ui)
    expected_home = Window.prepare_url("http://localhost/home")
    assert ui2.last_url == expected_home
    assert_receive {:content_show, :fake_webview, :fake_frame, ^expected_home, false}

    {:noreply, ui3} = Window.handle_cast({:show, nil}, ui2)
    assert ui3.last_url == expected_home
    assert_receive {:content_show, :fake_webview, :fake_frame, ^expected_home, true}

    {:noreply, ui4} = Window.handle_cast({:show, "http://localhost/other"}, ui3)
    expected_other = Window.prepare_url("http://localhost/other")
    assert ui4.last_url == expected_other
    assert_receive {:content_show, :fake_webview, :fake_frame, ^expected_other, false}
  end

  test "init forwards hidden: true to Platform.Window.open and skips initial show" do
    {:fake_frame, _ui} =
      Window.init(
        app: :desktop,
        id: :hidden_opt_test_true,
        title: "Hidden",
        hidden: true,
        url: "http://localhost/home"
      )

    assert_receive {:open, opts}
    assert Keyword.fetch!(opts, :hidden) == true
    refute_receive {:"$gen_cast", {:show, _}}, 50
  end

  test "init forwards hidden: false to Platform.Window.open and schedules initial show" do
    {:fake_frame, _ui} =
      Window.init(
        app: :desktop,
        id: :hidden_opt_test_false,
        title: "Visible",
        hidden: false,
        url: "http://localhost/home"
      )

    assert_receive {:open, opts}
    assert Keyword.fetch!(opts, :hidden) == false
    assert_receive {:"$gen_cast", {:show, "http://localhost/home"}}
  end
end
