module test::gfx_wayland @test @feat(WAYLAND_ENABLED) @feat(NO_X11);
import std::gfx;

fn void set_window_icon()
{
	if (catch gfx::init("icon", {})) return;
	defer gfx::finalize();
	GfxWindow*? win = gfx::create_window("icon", 100, 100, 64, 64, {});
	if (catch win) return;
	defer win.destroy();

	char[32 * 32 * 4] pixels;
	if (!win.set_icon(&pixels, 32, 32, RGBA8)) return; // No xdg-toplevel-icon support.

	void* display = wl_proxy_get_display(win.src.surface);
	assert(wl_display_roundtrip(display) >= 0, "the connection was closed after set_icon");
	assert(wl_display_get_error(display) == 0, "protocol error after set_icon (no_buffer = 3 on xdg_toplevel_icon_v1)");
}

fn void hide_and_show_layer_window()
{
	if (catch gfx::init("layer", {})) return;
	defer gfx::finalize();
	WlLayerConfig config = { .layer = TOP, .namespace = "test" };
	GfxWindow*? win = gfx::create_layer_window("layer", 100, 40, config);
	if (catch win) return; // No zwlr_layer_shell_v1.
	defer win.destroy();

	win.hide();
	win.show();
	assert(win.src.configured, "show() returned before the layer surface was configured again");
}

fn void hide_and_show_window()
{
	if (catch gfx::init("xdg", {})) return;
	defer gfx::finalize();
	GfxWindow*? win = gfx::create_window("xdg", 100, 100, 100, 40, {});
	if (catch win) return;
	defer win.destroy();

	win.hide();
	win.show();
	assert(win.src.configured, "show() returned before the xdg surface was configured again");
}

// Wayland has no request to undo xdg_toplevel.set_minimized, only the user can restore the window.
fn void restore_minimized_window()
{
	if (catch gfx::init("minimize", {})) return;
	defer gfx::finalize();
	GfxWindow*? win = gfx::create_window("minimize", 100, 100, 100, 40, {});
	if (catch win) return;
	defer win.destroy();

	win.minimize();
	assert(win.is_minimized());
	win.restore(); // No events are pumped in between, so nothing can have returned focus to the window.
	assert(win.is_minimized(), "restore() on a minimized Wayland window must not report it as restored");
}

module test::gfx_wayland @feat(WAYLAND_ENABLED) @feat(NO_X11);

extern fn void* wl_proxy_get_display(void* proxy) @cname("wl_proxy_get_display");
extern fn int wl_display_roundtrip(void* display) @cname("wl_display_roundtrip");
extern fn int wl_display_get_error(void* display) @cname("wl_display_get_error");
