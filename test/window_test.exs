defmodule DesktopWindowTest do
  use ExUnit.Case

  test "prepare_url" do
    assert Desktop.Window.prepare_url(nil) == nil

    expected = "/some/?k=" <> Desktop.Auth.login_key()
    assert Desktop.Window.prepare_url("/some/?k=123") == expected
    assert Desktop.Window.prepare_url("/some/") == expected

    expected = "/some/?bla=something_cool&k=" <> Desktop.Auth.login_key()
    assert Desktop.Window.prepare_url("/some/?bla=something_cool") == expected
    assert Desktop.Window.prepare_url("/some/?bla=something_cool&k=xx") == expected
  end

  test "redact_url" do
    assert Desktop.Window.redact_url(nil) == nil
    assert Desktop.Window.redact_url("/plain/path") == "/plain/path"

    assert Desktop.Window.redact_url("http://localhost:51050/home?a=1") ==
             "http://localhost:51050/home?a=1"

    assert Desktop.Window.redact_url("http://localhost:51050/call/to/Zone/0x123?k=SECRETTOKEN") ==
             "http://localhost:51050/call/to/Zone/0x123?k=REDACTED"

    redacted = Desktop.Window.redact_url("http://localhost:51050/call?foo=1&k=SECRET&bar=2")
    uri = URI.parse(redacted)
    assert URI.decode_query(uri.query) == %{"foo" => "1", "k" => "REDACTED", "bar" => "2"}
    refute redacted =~ "SECRET"
  end
end
