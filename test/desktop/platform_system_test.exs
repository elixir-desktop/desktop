defmodule Desktop.Platform.SystemTest do
  use ExUnit.Case, async: false

  alias Desktop.Platform.System, as: PlatformSystem

  defmodule StubBackend do
    # Minimal stand-in: Platform.System.os_description/0 uses with_wx_env/1, which may
    # call set_env/1 when Desktop.Env is up.
    def set_env(_env), do: :ok
    def os_description, do: Process.get(:stub_os_description)
  end

  setup do
    previous = Application.get_env(:desktop, :backend, :auto)
    Application.put_env(:desktop, :backend, StubBackend)

    on_exit(fn ->
      Application.put_env(:desktop, :backend, previous)
    end)

    :ok
  end

  test "os_description normalizes charlist and binary" do
    Process.put(:stub_os_description, ~c"Mock OS")
    assert PlatformSystem.os_description() == "Mock OS"

    Process.put(:stub_os_description, "Linux Desktop")
    assert PlatformSystem.os_description() == "Linux Desktop"
  end

  test "os_description trims blank values to nil" do
    Process.put(:stub_os_description, "   ")
    assert PlatformSystem.os_description() == nil

    Process.put(:stub_os_description, ~c"")
    assert PlatformSystem.os_description() == nil

    Process.put(:stub_os_description, nil)
    assert PlatformSystem.os_description() == nil
  end
end

defmodule Desktop.Platform.SystemCustomEventTest do
  use ExUnit.Case, async: false

  alias Desktop.Platform.System, as: PlatformSystem

  defmodule StubBackend do
    def set_env(_env), do: :ok

    def custom_event(event, args) do
      send(Process.get(:stub_test_pid), {:custom_event, event, args})
      :ok
    end
  end

  setup do
    previous = Application.get_env(:desktop, :backend, :auto)
    Application.put_env(:desktop, :backend, StubBackend)
    Process.put(:stub_test_pid, self())

    on_exit(fn ->
      Application.put_env(:desktop, :backend, previous)
    end)

    :ok
  end

  test "custom_event delegates to backend" do
    assert :ok = PlatformSystem.custom_event(:share, ["/tmp/a"])
    assert_receive {:custom_event, :share, ["/tmp/a"]}
  end
end

defmodule Desktop.Platform.SystemPrepareShutdownTest do
  use ExUnit.Case, async: false

  alias Desktop.Platform.System, as: PlatformSystem

  defmodule StubBackend do
    def prepare_shutdown do
      send(Process.get(:stub_test_pid), :prepare_shutdown)
      :ok
    end
  end

  setup do
    previous = Application.get_env(:desktop, :backend, :auto)
    Application.put_env(:desktop, :backend, StubBackend)
    Process.put(:stub_test_pid, self())

    on_exit(fn ->
      Application.put_env(:desktop, :backend, previous)
    end)

    :ok
  end

  test "prepare_shutdown delegates to backend" do
    assert :ok = PlatformSystem.prepare_shutdown()
    assert_receive :prepare_shutdown
  end

  test "request_restart returns :unsupported when backend does not implement it" do
    assert :unsupported = PlatformSystem.request_restart()
  end
end

defmodule Desktop.Platform.SystemRestartTest do
  use ExUnit.Case, async: false

  alias Desktop.Platform.System, as: PlatformSystem

  defmodule RestartBackend do
    def request_restart do
      send(Process.get(:stub_test_pid), :request_restart)
      :ok
    end
  end

  setup do
    previous_backend = Application.get_env(:desktop, :backend, :auto)
    previous_edw_port = System.get_env("EDW_PORT")
    previous_os = System.get_env("ELIXIR_DESKTOP_OS")

    Application.put_env(:desktop, :backend, RestartBackend)
    Process.put(:stub_test_pid, self())

    on_exit(fn ->
      Application.put_env(:desktop, :backend, previous_backend)

      if previous_edw_port,
        do: System.put_env("EDW_PORT", previous_edw_port),
        else: System.delete_env("EDW_PORT")

      if previous_os,
        do: System.put_env("ELIXIR_DESKTOP_OS", previous_os),
        else: System.delete_env("ELIXIR_DESKTOP_OS")
    end)

    :ok
  end

  test "request_restart delegates to backend when implemented" do
    assert :ok = PlatformSystem.request_restart()
    assert_receive :request_restart
  end

  test "Desktop.OS.restart_strategy/0 uses :host_restart whenever EDW_PORT is set" do
    System.delete_env("ELIXIR_DESKTOP_OS")
    System.put_env("EDW_PORT", "12345")
    assert Desktop.OS.host_managed?()
    assert Desktop.OS.restart_strategy() == :host_restart
  end

  test "Desktop.OS.restart_strategy/0 falls back to :init_restart on mobile without EDW_PORT" do
    System.delete_env("EDW_PORT")
    System.put_env("ELIXIR_DESKTOP_OS", "android")
    refute Desktop.OS.host_managed?()
    assert Desktop.OS.restart_strategy() == :init_restart

    System.put_env("ELIXIR_DESKTOP_OS", "ios")
    assert Desktop.OS.restart_strategy() == :init_restart
  end
end
