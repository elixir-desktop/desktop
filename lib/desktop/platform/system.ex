defmodule Desktop.Platform.System do
  @moduledoc false

  alias Desktop.Platform.Helpers

  @callback init_env() :: {wx :: term(), env :: term()}
  @callback subscribe_events() :: :ok
  @callback set_env(env :: term()) :: :ok
  @callback get_env() :: term()
  @callback locale() :: String.t() | nil
  @callback connect_menu(
              object :: term(),
              command :: atom(),
              callback :: function(),
              id :: term()
            ) ::
              term()
  @callback wx_available?() :: boolean()
  @callback open_external_url(String.t()) :: :ok
  @callback os_description() :: String.t() | charlist() | nil
  @callback custom_event(event :: atom(), args :: list()) :: :ok
  @callback activate_event_active?(event :: term()) :: boolean()
  @callback prepare_shutdown() :: :ok
  @callback request_restart() :: :ok | :unsupported
  @optional_callbacks [request_restart: 0]

  def init_env, do: impl().init_env()
  def subscribe_events, do: impl().subscribe_events()
  def set_env(env), do: impl().set_env(env)
  def get_env, do: impl().get_env()
  def locale, do: Helpers.with_wx_env(fn -> impl().locale() end)

  def connect_menu(object, command, callback, id \\ nil) do
    Helpers.with_wx_env(fn -> impl().connect_menu(object, command, callback, id) end)
  end

  def wx_available?, do: impl().wx_available?()

  # wxWebView and other OTP APIs pass URLs as charlists; backends expect binaries.
  def open_external_url(url) when is_list(url), do: open_external_url(List.to_string(url))

  def open_external_url(url) when is_binary(url) do
    Helpers.with_wx_env(fn -> impl().open_external_url(url) end)
  end

  @doc """
  Returns a human-readable OS / device description string.

  Replaces direct `:wx_misc.getOsDescription/0` calls so apps work on all
  backends (Wx, Json/mobile bridge, Browser). Returns `nil` when unavailable.
  """
  def os_description do
    raw =
      Helpers.with_wx_env(fn ->
        case impl().os_description() do
          desc when is_binary(desc) -> desc
          desc when is_list(desc) -> List.to_string(desc)
          _ -> nil
        end
      end)

    if raw do
      case String.trim(raw) do
        "" -> nil
        trimmed -> trimmed
      end
    end
  end

  @doc """
  Sends a native-host custom event over the mobile bridge.

  Replaces direct `GenServer.call(Bridge, {:bridge_call, …})` with
  `[:custom_event, event, args]` JSON. No-op (`:ok`) on Wx/Browser backends
  or when the bridge transport is not running.
  """
  def custom_event(event, args \\ []) when is_atom(event) and is_list(args) do
    Helpers.with_wx_env(fn -> impl().custom_event(event, args) end)
  end

  def activate_event_active?(event),
    do: Helpers.with_wx_env(fn -> impl().activate_event_active?(event) end)

  @doc """
  Notifies the native host before BEAM halts so host-first runtimes (e.g.
  DesktopWebView) can suppress BEAM respawn during a user-initiated quit.
  """
  def prepare_shutdown, do: impl().prepare_shutdown()

  @doc """
  Asks a host-first runtime (e.g. DesktopWebView) to tear down native UI and
  restart BEAM with a short force-kill deadline and zero crash backoff.

  Returns `:ok` if accepted by the host, or `:unsupported` when the active
  backend or host does not support host-orchestrated restarts.
  """
  def request_restart do
    backend = impl()

    if Code.ensure_loaded?(backend) and function_exported?(backend, :request_restart, 0) do
      backend.request_restart()
    else
      :unsupported
    end
  end

  defp impl, do: Desktop.Platform.backend()
end
