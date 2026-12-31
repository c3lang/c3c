module test::gfx_wayland @test @feat(WAYLAND_ENABLED) @feat(NO_X11);
import std::gfx @public, std::time;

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

fn void show_window_created_hidden()
{
	if (catch gfx::init("hidden", { .init_opengl })) return;
	defer gfx::finalize();
	GfxWindow*? win = gfx::create_window("hidden", 100, 100, 100, 40, { .open_gl, .hide });
	if (catch win) return;
	defer win.destroy();

	assert(!win.src.configured);
	win.show(); // Blocked forever, a surface that never had a buffer was not configured again.
	assert(win.src.configured);
}

fn void hide_window_with_unread_configure()
{
	if (catch gfx::init("unread", {})) return;
	defer gfx::finalize();
	GfxWindow*? win = gfx::create_window("unread", 100, 100, 100, 40, {});
	if (catch win) return;
	defer win.destroy();

	void* display = wl_proxy_get_display(win.src.surface);
	for (int i = 0; i < 20; i++)
	{
		win.hide();
		assert(wl_display_roundtrip(display) >= 0, "the connection was closed after hide()");
		win.show();
		_draw(win);
	}
}

fn void draw_hidden_window()
{
	if (catch gfx::init("draw", {})) return;
	defer gfx::finalize();
	GfxWindow*? win = gfx::create_window("draw", 100, 100, 100, 40, {});
	if (catch win) return;
	defer win.destroy();

	win.hide();
	_draw(win);
	void* display = wl_proxy_get_display(win.src.surface);
	assert(wl_display_roundtrip(display) >= 0, "the connection was closed after drawing");
}

fn void swap_with_vsync_after_show()
{
	if (catch gfx::init("vsync", { .init_opengl })) return;
	defer gfx::finalize();
	GfxWindow*? win = gfx::create_window("vsync", 100, 100, 100, 40, { .open_gl });
	if (catch win) return;
	defer win.destroy();

	if (catch win.set_opengl_swap_interval(1)) return;
	if (!_is_frame_shown(win)) return;
	win.swap_opengl_buffers();
	win.hide();
	win.swap_opengl_buffers();
	void* display = wl_proxy_get_display(win.src.surface);
	assert(wl_display_roundtrip(display) >= 0, "the connection was closed after swapping");
	win.show();
	win.swap_opengl_buffers(); // Blocked forever, waiting for the frame before hide().
}

fn void finish_frames_before_hide()
{
	if (catch gfx::init("frames", {})) return;
	defer gfx::finalize();
	GfxWindow*? win = gfx::create_window("frames", 100, 100, 100, 40, {});
	if (catch win) return;
	defer win.destroy();

	if (!_is_frame_shown(win)) return;
	bool shown;
	WlCallbackListener listener = { .done = &_set_flag };
	WlProxy* callback = wl::wl_surface_frame(win.src.surface);
	defer wl::wl_callback_destroy(callback);
	wl::wl_callback_add_listener(callback, &listener, &shown);
	_draw(win);
	win.src.has_swapchain = true;
	win.hide();
	assert(shown, "hide() dropped a frame that a Vulkan driver would wait for");
}

fn void hide_focused_opengl_window()
{
	if (catch gfx::init("focus", { .init_opengl })) return;
	defer gfx::finalize();
	GfxWindow*? win = gfx::create_window("focus", 100, 100, 100, 40, { .open_gl });
	if (catch win) return;
	defer win.destroy();

	win.internal.in_focus = true;
	wl::ctx.kb_owner = win;
	wl::ctx.mouse_owner = win;
	win.hide();
	assert(!win.internal.in_focus && !wl::ctx.kb_owner && !wl::ctx.mouse_owner);
}

fn void lose_focus_during_show()
{
	if (catch gfx::init("fullscreen", {})) return;
	defer gfx::finalize();
	GfxWindow*? win = gfx::create_window("fullscreen", 100, 100, 100, 40, {});
	if (catch win) return;
	defer win.destroy();

	win.internal.flags.fullscreen = true;
	// As while show() waits.
	win.src.configured = false;
	gfx::_window_focus_callback(win, false);
	win.src.configured = true;
	assert(!win.src.minimized, "the focus loss from hide() minimized the window");
}

fn void lose_connection()
{
	if (catch gfx::init("lost", {})) return;
	defer gfx::finalize();
	GfxWindow*? win = gfx::create_window("lost", 100, 100, 100, 40, {});
	if (catch win) return;
	defer win.destroy();
	while (try gfx::poll());
	assert(!win.should_close());

	shutdown(wl_display_get_fd(wl_proxy_get_display(win.src.surface)), 2);
	_draw(win); // Makes the next flush fail before the closed connection has been read.
	int closes;
	while FOREVER: (true)
	{
		GfxEvent? event = gfx::wait(gfx::WAIT_FOREVER);
		if (catch err = event)
		{
			if (err == NO_MORE_ELEMENT) continue;
			assert(err == gfx::WAYLAND_CONNECTION_LOST);
			break FOREVER;
		}
		if (event.type == WINDOW_CLOSE) closes++;
	}
	assert(closes == 1);
	assert(win.should_close());
	win.hide();
	win.show();
	assert(@catch(gfx::poll()) == gfx::WAYLAND_CONNECTION_LOST);
	assert(@catch(gfx::wait(time::sec(1))) == gfx::WAYLAND_CONNECTION_LOST);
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
import std::gfx @public, std::time;

extern fn void* wl_proxy_get_display(void* proxy) @cname("wl_proxy_get_display");
extern fn int wl_display_roundtrip(void* display) @cname("wl_display_roundtrip");
extern fn int wl_display_get_error(void* display) @cname("wl_display_get_error");
extern fn int wl_display_get_fd(void* display) @cname("wl_display_get_fd");
extern fn CInt shutdown(CInt fd, CInt how) @cname("shutdown");

fn void _draw(GfxWindow* win)
{
	char[100 * 40 * 4] pixels;
	GfxSurface* surface = gfx::create_surface(&pixels, 100, 40, RGBA8, win)!!;
	defer surface.destroy();
	win.blit_surface(surface);
}

fn void _set_flag(void* data, WlProxy* callback, uint time)
{
	*(bool*)data = true;
}

// Nothing is shown while the screen is off or locked.
fn bool _is_frame_shown(GfxWindow* win)
{
	bool shown;
	WlCallbackListener listener = { .done = &_set_flag };
	WlProxy* callback = wl::wl_surface_frame(win.src.surface);
	defer wl::wl_callback_destroy(callback);
	wl::wl_callback_add_listener(callback, &listener, &shown);
	if (win.src.ctx.egl)
	{
		win.swap_opengl_buffers();
	}
	else
	{
		_draw(win);
	}
	for (int i = 0; i < 20 && !shown; i++) (void)gfx::wait(time::ms(50));
	return shown;
}
