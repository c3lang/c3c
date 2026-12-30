module std::gfx::wl @feat(WAYLAND_ENABLED) @private;
import std::math, std::collections, libc, std::os::posix, std::net::os, std::net::url, std::os::env, std::time::clock, std::time;
import std::gfx::egl, std::gfx @public, std::io;

const String OWN_SELECTION_MIME @local = "application/x-c3-gfx-%d";
// Larger texts are split over several polls.
const sz MAX_BYTES_PER_POLL @local = mem::MB;

struct WlSelectionTransfer
{
	int fd;
	String text;
	String unsent;
	Clock last_progress;
}

struct WlSelectionPaste
{
	bool is_active;
	int fd;
	List{char} bytes;
	Clock last_progress;
}

struct GfxWaylandCtx
{
	WlDisplay* wl_display;
	WlProxy* registry;
	WlProxy* compositor;
	WlProxy* seat;
	WlProxy* shm;
	WlProxy* wl_pointer;
	WlProxy* wl_keyboard;
	WlProxy* xdg_wm_base;
	WlProxy* decoration_manager;
	WlProxy* constraint_manager;
	WlProxy* relative_pointer_manager;
	WlProxy* relative_pointer;
	WlProxy* icon_manager;
	WlProxy* xdg_output_manager;
	WlProxy* layer_shell;
	WlProxy* wp_pointer_warp;
	WlProxy* data_device_manager;
	WlProxy* data_device;
	WlProxy* dnd_offer;
	GfxWindow* dnd_win;
	uint dnd_serial;
	WlCursorTheme* wl_cursor_theme;
	WlProxy* cursor_surface;
	WlProxy* selection_source;
	WlProxy* selection_offer;
	WlProxy* selection_sync;
	List{WlSelectionTransfer} selection_transfers;
	WlSelectionPaste selection_paste;
	uint input_serial;
	GfxWindow* mouse_owner;
	GfxWindow* kb_owner;
	uint mouse_enter_serial;
	XkbContext* xkb_context;
	XkbKeymap* keymap;
	XkbState* xkb_state;
	XkbComposeState* compose_state;
	int wl_repeat_info_rate;
	int wl_repeat_info_delay;
	uint last_key;
	Clock last_key_time;
	bool woken;
}

GfxWaylandCtx ctx;


// --- Gfx

fn void? init_platform(String class_name, GfxInitOption flags)
{
	ctx = { .wl_display = wl_display_connect(null) };
	ctx.selection_transfers.init(mem);
	if (!ctx.wl_display) return gfx::WAYLAND_DISPLAY_NOT_LOADED~;

	ctx.compositor = null;
	ctx.registry = wl_display_get_registry(ctx.wl_display);
	static WlRegistryListener listener = { .global = &_global_registry_cb, .global_remove = &_global_registry_remove_cb };

	wl_registry_add_listener(ctx.registry, &listener, null);
	wl_display_roundtrip(ctx.wl_display);
	wl_display_roundtrip(ctx.wl_display); // This second roundtrip during Wayland init is intentional

	if (!ctx.compositor) return gfx::WAYLAND_COMPOSITOR_NOT_FOUND~;

	if (!ctx.wl_cursor_theme)
	{
		ctx.wl_cursor_theme = wl_cursor_theme_load(null, 24, ctx.shm);
		ctx.cursor_surface = wl_compositor_create_surface(ctx.compositor);
	}

	char[4] blk;
	gfx::_gfx.hidden_mouse = gfx::_create_mouse(&blk, { 1, 1 }, RGBA8) ?? null;

	static XdgWmBaseListener wm_base_listener = { .ping = &_xdg_wm_base_ping_cb };
	xdg_wm_base_add_listener(ctx.xdg_wm_base, &wm_base_listener, null);

	ctx.xkb_context = xkb_context_new(XKB_CONTEXT_NO_FLAGS);

	static WlDataDeviceListener data_device_listener = {
		.data_offer = &_data_device_data_offer_cb,
		.enter = &_data_device_enter_cb,
		.leave = &_data_device_leave_cb,
		.motion = &_data_device_motion_cb,
		.drop = &_data_device_drop_cb,
		.selection = &_data_device_selection_cb
	};

	if (ctx.seat && ctx.data_device_manager)
	{
		ctx.data_device = wl_data_device_manager_get_data_device(ctx.data_device_manager, ctx.seat);
		wl_data_device_add_listener(ctx.data_device, &data_device_listener, null);
	}
}

fn void destroy_platform()
{
	while (ctx.selection_transfers.len()) _end_transfer(ctx.selection_transfers.len() - 1);
	ctx.selection_transfers.free();
	_end_paste(&ctx.selection_paste);
	if (gfx::_gfx.unix_clipboard) free(gfx::_gfx.unix_clipboard);
	if (ctx.wl_pointer) wl_pointer_release(ctx.wl_pointer);
	if (ctx.wl_keyboard) wl_keyboard_release(ctx.wl_keyboard);
	if (ctx.registry) wl_registry_destroy(ctx.registry);
	if (ctx.decoration_manager) zxdg_decoration_manager_v1_destroy(ctx.decoration_manager);
	if (ctx.relative_pointer_manager) zwp_relative_pointer_manager_v1_destroy(ctx.relative_pointer_manager);
	if (ctx.relative_pointer) zwp_relative_pointer_v1_destroy(ctx.relative_pointer);
	if (ctx.constraint_manager) zwp_pointer_constraints_v1_destroy(ctx.constraint_manager);
	if (ctx.icon_manager) xdg_toplevel_icon_manager_v1_destroy(ctx.icon_manager);
	if (ctx.xdg_output_manager) zxdg_output_manager_v1_destroy(ctx.xdg_output_manager);
	if (ctx.layer_shell)
	{
		if (wl_proxy_get_version(ctx.layer_shell) >= 3)
		{
			zwlr_layer_shell_v1_destroy(ctx.layer_shell);
		}
		else
		{
			wl_proxy_destroy(ctx.layer_shell);
		}
	}
	if (ctx.selection_source) wl_data_source_destroy(ctx.selection_source);
	if (ctx.selection_sync) wl_callback_destroy(ctx.selection_sync);
	_wl_data_offer_destroy_with_data(ctx.selection_offer);
	if (ctx.data_device)
	{
		if (wl_proxy_get_version(ctx.data_device) >= 2)
		{
			wl_data_device_release(ctx.data_device);
		}
		else
		{
			wl_data_device_destroy(ctx.data_device);
		}
	}
	if (ctx.data_device_manager)
	{
		if (wl_proxy_get_version(ctx.data_device_manager) >= 4)
		{
			wl_data_device_manager_release(ctx.data_device_manager);
		}
		else
		{
			wl_data_device_manager_destroy(ctx.data_device_manager);
		}
	}
	if (ctx.wl_cursor_theme) wl_cursor_theme_destroy(ctx.wl_cursor_theme);
	_wl_data_offer_destroy_with_data(ctx.dnd_offer);
	ctx.dnd_offer = null;
	ctx.dnd_win = null;
	if (ctx.wp_pointer_warp) wp_pointer_warp_v1_destroy(ctx.wp_pointer_warp);
	if (gfx::_gfx.hidden_mouse) free_mouse(gfx::_gfx.hidden_mouse);
	if (ctx.cursor_surface) wl_surface_destroy(ctx.cursor_surface);
	if (ctx.shm) wl_shm_destroy(ctx.shm);
	if (ctx.seat) wl_seat_destroy(ctx.seat);
	if (ctx.xdg_wm_base) xdg_wm_base_destroy(ctx.xdg_wm_base);
	if (ctx.compositor) wl_compositor_destroy(ctx.compositor);
	if (ctx.wl_display) wl_display_disconnect(ctx.wl_display);

	if (ctx.compose_state) xkb_compose_state_unref(ctx.compose_state);
	if (ctx.xkb_state)     xkb_state_unref(ctx.xkb_state);
	if (ctx.keymap)        xkb_keymap_unref(ctx.keymap);
	if (ctx.xkb_context)   xkb_context_unref(ctx.xkb_context);

	ctx = {};
}

fn bool _send_key_repeat_maybe(bool cancel_read = false) @local
{
	if (ctx.wl_repeat_info_rate && ctx.last_key && ctx.kb_owner
		&& ctx.last_key_time.to_now() >= time::NANO_DURATION_ZERO)
	{
		if (cancel_read) wl_display_cancel_read(ctx.wl_display);

		GfxKey gfx_key = gfx::key_from_api(ctx.last_key + 8);
		gfx::_key_callback(ctx.kb_owner, gfx_key, ctx.kb_owner.internal.mod, true, true);
		_send_key_event(ctx.last_key);

		ctx.last_key_time = clock::now() + time::from_float(1.0 / ctx.wl_repeat_info_rate).to_nano();
		return true;
	}
	return false;
}

fn void poll_events_platform()
{
	gfx::_reset_prev_state();
	_continue_transfers();
	_continue_requested_paste();

	defer _check_connection();
	wl_display_flush(ctx.wl_display);

	_send_key_repeat_maybe();

	Posix_pollfd fds = { .fd = wl_display_get_fd(ctx.wl_display), .events = os::POLLIN };

	while (true)
	{
		while (wl_display_prepare_read(ctx.wl_display) != 0)
		{
			if (wl_display_dispatch_pending(ctx.wl_display) != 0) return;
		}

		if (os::poll(&fds, 1, 0) <= 0)
		{
			wl_display_cancel_read(ctx.wl_display);
			return;
		}

		if (fds.revents & os::POLLIN == 0)
		{
			wl_display_cancel_read(ctx.wl_display);
			return;
		}
		if (wl_display_read_events(ctx.wl_display) == -1) return;
		if (wl_display_dispatch_pending(ctx.wl_display) != 0) return;
	}
}

fn void _check_connection() @local
{
	if (gfx::_gfx.connection_lost || !wl_display_get_error(ctx.wl_display)) return;
	gfx::_gfx.connection_lost = true;
	log::error("The Wayland connection was lost.", category: log::CATEGORY_VIDEO);
	foreach (win : gfx::_gfx.windows)
	{
		if (!win.internal.is_collected && !win.internal.should_close) gfx::_window_close_callback(win);
	}
}

// The compositor's reply to wl_display.sync arrives on the display descriptor, which
// is what a blocked _wait_platform is already polling. The callback signals the wake
// and destroys the proxy to prevent leaks.
fn void _sync_done_cb(void* data, WlProxy* callback, uint callback_data) @local
{
	ctx.woken = true;
	wl_callback_destroy(callback);
}

<*
 Interrupt a blocked _wait_platform.
*>
fn void wake()
{
	if (!ctx.wl_display) return;
	static WlCallbackListener listener = { .done = &_sync_done_cb };
	WlProxy* callback = wl_display_sync(ctx.wl_display);
	if (!callback) return;
	wl_callback_add_listener(callback, &listener, null);
	wl_display_flush(ctx.wl_display);
}

fn void? _wait_platform(Duration duration)
{
	Clock start = clock::now();
	bool infinity = duration == gfx::WAIT_FOREVER;
	ctx.woken = false;

	List{Posix_pollfd} fds;
	fds.init(mem);
	defer fds.free();
	defer _check_connection();
	defer catch wl_display_cancel_read(ctx.wl_display);

	gfx::_reset_prev_state();
	while (true)
	{
		while (wl_display_prepare_read(ctx.wl_display))
		{
			// Events handled or error occured
			if (wl_display_dispatch_pending(ctx.wl_display) < 0) return io::GENERAL_ERROR~;
			if (gfx::_gfx.event_len > 0 || ctx.woken) return;
		}
		// Any other error is a lost connection, which has to be read to be noticed.
		bool needs_flush = wl_display_flush(ctx.wl_display) == -1 && libc::errno() == EAGAIN;
		while (true)
		{
			long ms = -1;
			if (!infinity)
			{
				Duration remaining = duration - start.to_now().to_duration();
				if (remaining <= time::DURATION_ZERO) return io::GENERAL_ERROR~;
				ms = min(remaining.to_ms(), CInt::max);
				if (!ms) ms = 1;
			}
			if (_send_key_repeat_maybe(true)) return;
			if (ctx.wl_repeat_info_rate && ctx.last_key)
			{
				long repeat_ms = max(-ctx.last_key_time.to_now().to_ms(), 1);
				ms = infinity ? repeat_ms : min(ms, repeat_ms);
			}
			_continue_transfers();
			_continue_requested_paste();
			if (gfx::_gfx.clipboard_reply.is_ready)
			{
				wl_display_cancel_read(ctx.wl_display);
				return;
			}
			fds.clear();
			fds.push({ .fd = wl_display_get_fd(ctx.wl_display), .events = os::POLLIN | (needs_flush ? os::POLLOUT : 0) });
			foreach (&transfer : ctx.selection_transfers)
			{
				fds.push({ .fd = transfer.fd, .events = os::POLLOUT });
				ms = gfx::_limit_wait(ms, transfer.last_progress);
			}
			if (ctx.selection_paste.is_active)
			{
				fds.push({ .fd = ctx.selection_paste.fd, .events = os::POLLIN });
				ms = gfx::_limit_wait(ms, ctx.selection_paste.last_progress);
			}
			int ready = os::poll(fds.array_view().ptr, (Posix_nfds_t)fds.len(), (CInt)ms);
			if (ready < 0)
			{
				switch (libc::errno())
				{
					case EINTR:
					case EAGAIN:
						continue;
					default:
						return io::GENERAL_ERROR~;
				}
			}
			if (!ready) continue;
			Posix_pollfd display = fds[0];
			if (needs_flush && display.revents & os::POLLOUT)
			{
				needs_flush = wl_display_flush(ctx.wl_display) == -1 && libc::errno() == EAGAIN;
			}
			if (display.revents & os::POLLIN)
			{
				if (wl_display_read_events(ctx.wl_display) == -1) return;
				break;
			}
			if (display.revents & (os::POLLERR | os::POLLHUP | os::POLLNVAL)) return io::GENERAL_ERROR~;
		}
		if (wl_display_dispatch_pending(ctx.wl_display) < 0) return io::GENERAL_ERROR~;
		if (gfx::_gfx.event_len > 0 || ctx.woken) return;
	}
}

// --- GfxMonitor functions

fn GfxGammaRamp monitor_get_gamma_ramp(GfxMonitor* monitor, Allocator a) => {};

fn GfxMonitorMode[] monitor_get_modes(GfxMonitor* monitor)
{
	List{GfxMonitorMode} modes;
	for (int i = 0; i < monitor.node.mode_count; i++)
	{
		modes.push(monitor.node.modes[i]);
	}
	return modes.array_view();
}

fn GfxRect monitor_get_workarea(GfxMonitor* monitor)
{
	return { ...monitor.origin, ...monitor.mode.size };
}

fn void monitor_node_free(GfxMonitorNode* node)
{
	foreach (win : gfx::_gfx.windows)
	{
		if (win.src.active_monitor == node) win.src.active_monitor = null;
		if (win.src.role.layer.monitor == &node.mon) win.src.role.layer.monitor = null;
	}
	if (node.output) wl_output_release(node.output);
	if (node.xdg_output) zxdg_output_v1_destroy(node.xdg_output);
	if (node.modes)
	{
		free(node.modes);
		node.mode_count = 0;
	}
	node.output = null;
	node.xdg_output = null;
	node.modes = null;
}

fn void? monitor_request_mode(GfxMonitor* mon, GfxMonitorMode* mode, GfxMonitorModeRequest request)
{
	for (sz i = 0; i < mon.node.mode_count; i++)
	{
		if (!mode.equals_request(&mon.node.modes[i], request)) continue;
		(void)monitor_set_mode(mon, &mon.node.modes[i]);
		return;
	}
	return gfx::MONITOR_MODE_CHANGE_FAILED~;
}

fn void? monitor_set_gamma(GfxMonitor* monitor, float gamma) => NOT_IMPLEMENTED~;

fn void? monitor_set_gamma_ramp(GfxMonitor* monitor, GfxGammaRamp ramp) => NOT_IMPLEMENTED~;

fn void? monitor_set_mode(GfxMonitor* mon, GfxMonitorMode* mode) => NOT_IMPLEMENTED~;

fn void poll_monitors()
{
	gfx::_gfx.monitors.primary = gfx::_gfx.monitors.list.head;
}

// --- GfxMouse and mouse related

fn GfxMouse*? create_mouse(char* data, GfxSize size, GfxFormat format)
{
	GfxSurface* surface = gfx::create_surface(data, ...size, format)!;
	surface.native.wl_buffer = wl_shm_pool_create_buffer(surface.native.pool, 0, ...surface.size, surface.size.x * 4, WL_SHM_FORMAT_ARGB8888);
	GfxSize min = math::min(size, surface.size);
	gfx::copy_image_data(surface.native.buffer, min.x, min.y, surface.native.format, surface.data, surface.format, null);
	return (GfxMouse*)surface;
}

fn GfxMouse*? create_standard_mouse(GfxMouseIcon mouse)
{
	ZString cursor_name;
	switch (mouse)
	{
		case NORMAL: cursor_name = "left_ptr";
		case ARROW: cursor_name = "left_ptr";
		case IBEAM: cursor_name = "xterm";
		case CROSSHAIR: cursor_name = "crosshair";
		case POINTING_HAND: cursor_name = "hand2";
		case RESIZE_EW: cursor_name = "sb_h_double_arrow";
		case RESIZE_NS: cursor_name = "sb_v_double_arrow";
		case RESIZE_NWSE: cursor_name = "top_left_corner";
		case RESIZE_NESW: cursor_name = "top_right_corner";
		case RESIZE_NW: cursor_name = "top_left_corner";
		case RESIZE_N: cursor_name = "top_side";
		case RESIZE_NE: cursor_name = "top_right_corner";
		case RESIZE_E: cursor_name = "right_side";
		case RESIZE_SE: cursor_name = "bottom_right_corner";
		case RESIZE_S: cursor_name = "bottom_side";
		case RESIZE_SW: cursor_name = "bottom_left_corner";
		case RESIZE_W: cursor_name = "left_side";
		case RESIZE_ALL: cursor_name = "fleur";
		case NOT_ALLOWED: cursor_name = "not-allowed";
		case WAIT: cursor_name = "watch";
		case PROGRESS: cursor_name = "watch";
		default: return gfx::MOUSE_NOT_SUPPORTED~;
	}

	WlCursor* wlcursor = wl_cursor_theme_get_cursor(ctx.wl_cursor_theme, cursor_name);
	if (!wlcursor) return gfx::MOUSE_NOT_SUPPORTED~;
	WlCursorImage* cursor_image = wlcursor.images[0];
	WlProxy* cursor_buffer = wl_cursor_image_get_buffer(cursor_image);

	GfxSurface* surface = mem::new(GfxSurface);
	surface.size = { (int)cursor_image.width, (int)cursor_image.height };
	surface.native.wl_buffer = cursor_buffer;
	surface.native.hotspot = { (int)cursor_image.hotspot_x, (int)cursor_image.hotspot_y };
	return (GfxMouse*)surface;
}

fn void free_mouse(GfxMouse* mouse)
{
	GfxSurface* surface = (GfxSurface*)mouse;
	surface.destroy();
}

fn GfxPoint get_global_mouse()
{
	return { -1, -1 };
}

// --- GfxWindow

fn void window_blit_surface(GfxWindow* win, GfxSurface* surface, GfxRect rect)
{
	if (!win.src.configured) return;
	GfxPoint min = math::min(win.size, surface.size);
	sz src_stride = (sz)surface.size.x * surface.format.channels;
	int dst_stride = surface.size.x * 4;
	surface.native.wl_buffer = wl_shm_pool_create_buffer(surface.native.pool, 0, ...min, dst_stride, WL_SHM_FORMAT_ARGB8888);
	gfx::copy_image_rect(surface.native.buffer, dst_stride, surface.native.format, surface.data, src_stride, surface.format, rect, surface.convert_fn);

	wl_surface_attach(win.src.surface, surface.native.wl_buffer, 0, 0);
	wl_surface_damage(win.src.surface, ...rect.origin, ...rect.size);
	wl_surface_commit(win.src.surface);
	wl_buffer_destroy(surface.native.wl_buffer);
	surface.native.wl_buffer = null;
}


fn void window_set_layer_anchor(GfxWindow* win, WlAnchor anchor)
{
	win.src.role.layer.anchor = anchor;
	_update_layer(win);
}

fn void window_set_layer_exclusive_zone(GfxWindow* win, int zone)
{
	win.src.role.layer.exclusive_zone = zone;
	_update_layer(win);
}

fn void window_set_layer_margin(GfxWindow* win, WlMargin margin)
{
	win.src.role.layer.margin = margin;
	_update_layer(win);
}

fn void window_set_layer_keyboard_interactivity(GfxWindow* win, WlKeyboardInteractivity mode)
{
	win.src.role.layer.keyboard = mode;
	_update_layer(win);
}

fn void window_set_layer(GfxWindow* win, WlLayer layer)
{
	win.src.role.layer.layer = layer;
	_update_layer(win);
}

fn void window_set_layer_exclusive_edge(GfxWindow* win, WlAnchor edge)
{
	win.src.role.exclusive_edge = edge;
	_update_layer(win);
}

fn void _update_layer(GfxWindow* win) @local
{
	WlProxy* surface = win.src.layer_surface;
	if (!surface) return;
	GfxWaylandRole* role = &win.src.role;
	WlLayerConfig* layer = &role.layer;
	uint version = wl_proxy_get_version(surface);
	zwlr_layer_surface_v1_set_size(surface, (uint)role.layer_size.x, (uint)role.layer_size.y);
	zwlr_layer_surface_v1_set_anchor(surface, (uint)layer.anchor);
	zwlr_layer_surface_v1_set_exclusive_zone(surface, layer.exclusive_zone);
	zwlr_layer_surface_v1_set_margin(surface, layer.margin.top, layer.margin.right, layer.margin.bottom, layer.margin.left);
	zwlr_layer_surface_v1_set_keyboard_interactivity(surface, (uint)layer.keyboard);
	if (version >= 2) zwlr_layer_surface_v1_set_layer(surface, (uint)layer.layer);
	if (version >= 5) zwlr_layer_surface_v1_set_exclusive_edge(surface, (uint)role.exclusive_edge);
	wl_surface_commit(win.src.surface);
}

fn void? window_create_platform(GfxWindow* win, String name, GfxWindowFlags flags, void* platform_data = null) => @pool()
{
	_init_base_surface(win);
	defer catch
	{
		if (!win.internal.is_collected) window_destroy_platform(win);
	}
	if (platform_data)
	{
		WlLayerConfig config = *(WlLayerConfig*)platform_data;
		// The caller may have passed a copy of the monitor.
		if (config.monitor) config.monitor = config.monitor.node ? &config.monitor.node.mon : null;
		config.namespace = (config.namespace ?: "gfx-layer").copy(mem);
		win.src.role = { .is_layer = true, .layer_size = win.size, .layer = config };
	}
	else
	{
		win.src.role.app_id = name.copy(mem);
	}
	_create_role(win)!;
	_init_graphics_and_show(win, flags)!;
}

fn void window_destroy_platform(GfxWindow* win)
{
	if (ctx.dnd_win == win)
	{
		_wl_data_offer_destroy_with_data(ctx.dnd_offer);
		ctx.dnd_offer = null;
		ctx.dnd_win = null;
	}
	if (ctx.mouse_owner == win) ctx.mouse_owner = null;
	if (ctx.kb_owner == win)
	{
		ctx.kb_owner = null;
		ctx.last_key = 0;
	}
	_destroy_role(win);
	if (win.src.confined_pointer) zwp_confined_pointer_v1_destroy(win.src.confined_pointer);
	wl_surface_destroy(win.src.surface);
	if (win.src.role.icon) xdg_toplevel_icon_v1_destroy(win.src.role.icon);
	if (win.src.role.icon_surface) win.src.role.icon_surface.destroy();
	free(win.src.role.app_id);
	free(win.src.role.title);
	free(win.src.role.layer.namespace);
}

fn GfxPoint window_fetch_size(GfxWindow* win) => win.get_size();

fn GfxMonitor*? window_find_monitor(GfxWindow* win)
{
	if (!win.src.active_monitor) return gfx::get_primary_monitor();
	return &win.src.active_monitor.mon;
}

fn void window_flash(GfxWindow* win, GfxFlashRequest request) {}

fn void window_focus(GfxWindow* win) {}

fn void window_hide(GfxWindow* win)
{
	win.internal.flags.hide = true;
	if (!_has_role(win)) return;
	GfxEglContext* egl = win.src.ctx.egl;
	if (win.src.has_swapchain) _wait_for_frames(win);
	// With vsync, a swap on another thread never ends once the window is unmapped.
	for (int i = 0; i < 100 && egl && egl.is_swapping; i++) os::poll(null, 0, 1);
	// Unmapping with a null buffer isn't enough: the compositor only configures the surface
	// again if it had a buffer, and configures sent before the unmap must not be acked.
	_destroy_role(win);

	// EGL may have queued frames on the surface. They would hold back removing the buffer, and
	// are never reported as shown, which the next swap may wait for.
	if (!egl || egl.wl_surface != win.src.surface) return;
	if (win.src.confined_pointer) zwp_confined_pointer_v1_destroy(win.src.confined_pointer);
	win.src.confined_pointer = null;
	_init_base_surface(win);
	if (egl::get_current_context() == egl.ctx) egl::set_current_window(win);
	// The compositor's own leave events don't name the new surface.
	if (ctx.mouse_owner == win) _pointer_leave_cb(null, ctx.wl_pointer, 0, win.src.surface);
	if (ctx.kb_owner == win) _keyboard_leave_cb(null, ctx.wl_keyboard, 0, win.src.surface);
}

<*
 Wait until the frames already presented are shown. The driver can wait forever for one that
 is still queued when the window is unmapped. An obscured window may never show them, so the
 wait is limited.

 @param [&inout] win
*>
fn void _wait_for_frames(GfxWindow* win) @local
{
	static WlCallbackListener listener = { .done = &_frame_done_cb };
	bool done;
	WlProxy* callback = wl_surface_frame(win.src.surface);
	defer wl_callback_destroy(callback);
	wl_callback_add_listener(callback, &listener, &done);
	wl_surface_commit(win.src.surface);
	Posix_pollfd readable = { .fd = wl_display_get_fd(ctx.wl_display), .events = os::POLLIN };
	Clock start = clock::now();
	while (!done && start.to_now().to_ms() < 100)
	{
		int events = wl_display_roundtrip(ctx.wl_display);
		if (events < 0 || !_has_role(win)) return;
		// Sway shows no frames until a new configure is committed.
		if (events) wl_surface_commit(win.src.surface);
		if (!done) os::poll(&readable, 1, 10);
	}
}

fn void _frame_done_cb(void* data, WlProxy* callback, uint time) @local
{
	*(bool*)data = true;
}

fn bool window_is_floating(GfxWindow* win) => !win.is_fullscreen() && !window_is_maximized(win);

fn bool window_is_hidden(GfxWindow* win) => win.internal.flags.hide;

fn bool window_is_maximized(GfxWindow* win) => win.src.maximized;

fn bool window_is_minimized(GfxWindow* win) => win.src.minimized;

fn void window_maximize_platform(GfxWindow* win)
{
	_toggle_maximized(win, true);
}

fn void window_minimize_platform(GfxWindow* win)
{
	// While show() waits, the focus loss from the last hide() may still arrive.
	if (!win.src.xdg_toplevel || !win.src.configured) return;
	if (window_is_maximized(win)) return;
	win.internal.old_bounds = win.bounds;
	win.src.minimized = true;
	xdg_toplevel_set_minimized(win.src.xdg_toplevel);
}

fn void window_move_mouse(GfxWindow* win, GfxPoint where)
{
	if (!ctx.wp_pointer_warp || !ctx.wl_pointer) return;
	wp_pointer_warp_v1_warp_pointer(ctx.wp_pointer_warp, win.src.surface, ctx.wl_pointer, wlfixed_from_int(where.x), wlfixed_from_int(where.y), ctx.mouse_enter_serial);
}

fn void window_move_platform(GfxWindow* win, GfxPoint where)
{
	win.origin = where;
}

fn void window_raise(GfxWindow* win) {}

fn void window_resize_platform(GfxWindow* win, GfxSize size)
{
	if (size.x <= 0 || size.y <= 0) return;
	win.size = size;
	if (ctx.compositor != null)
	{
		if (win.src.xdg_surface) xdg_surface_set_window_geometry(win.src.xdg_surface, 0, 0, ...size);
		win.src.role.layer_size = size;
		_update_layer(win);
		if (win.src.ctx.egl && win.src.ctx.egl.egl_window) wl_egl_window_resize(win.src.ctx.egl.egl_window, ...size, 0, 0);
	}
}

fn void window_restore_platform(GfxWindow* win)
{
	_toggle_maximized(win, false);
}

fn void window_set_aspect_ratio(GfxWindow* win, int w, int h)
{
	if (w == 0 && h == 0) return;
	window_set_max_size(win, { w, h });
}

fn void window_set_border(GfxWindow* win, bool border)
{
	win.internal.flags.no_border = !border;
	if (ctx.decoration_manager && win.src.decoration)
	{
		zxdg_toplevel_decoration_v1_set_mode(win.src.decoration, border ? ZXDG_TOPLEVEL_DECORATION_V1_MODE_SERVER_SIDE : ZXDG_TOPLEVEL_DECORATION_V1_MODE_CLIENT_SIDE);
	}
}

fn void window_set_capture_mouse_platform(GfxWindow* win, bool capture)
{
	if (!ctx.constraint_manager) return;

	if (!capture)
	{
		if (win.src.confined_pointer) zwp_confined_pointer_v1_destroy(win.src.confined_pointer);
		win.src.confined_pointer = null;
		return;
	}

	if (win.src.confined_pointer || !ctx.wl_pointer) return;

	win.src.confined_pointer = zwp_pointer_constraints_v1_confine_pointer(ctx.constraint_manager, win.src.surface, ctx.wl_pointer, null, ZWP_POINTER_CONSTRAINTS_V1_LIFETIME_PERSISTENT);
}

fn void window_set_floating(GfxWindow* win, bool floating) {}

fn void window_set_fullscreen(GfxWindow* win, bool fullscreen)
{
	if (win.src.role.is_layer) return;
	win.internal.flags.fullscreen = fullscreen;
	if (fullscreen) win.internal.old_bounds = win.bounds;
	if (!win.src.xdg_toplevel) return;
	if (fullscreen)
	{
		xdg_toplevel_set_fullscreen(win.src.xdg_toplevel, null);
	}
	else
	{
		xdg_toplevel_unset_fullscreen(win.src.xdg_toplevel);
	}
}

fn bool window_set_icon(GfxWindow* win, char* data, int w, int h, GfxFormat format, GfxWindowIconType type)
{
	if (win.src.role.is_layer || !ctx.icon_manager || w != h) return false;

	GfxSurface*? surface = gfx::create_surface(data, w, h, format);
	if (catch surface) return false;
	int min_w = w < surface.size.x ? w : surface.size.x;
	int min_h = h < surface.size.y ? h : surface.size.y;
	gfx::copy_image_data(surface.native.buffer, min_w, min_h, surface.native.format, surface.data, surface.format, null);
	WlProxy* icon = xdg_toplevel_icon_manager_v1_create_icon(ctx.icon_manager);
	if (!icon)
	{
		surface.destroy();
		return false;
	}
	surface.native.wl_buffer = wl_shm_pool_create_buffer(surface.native.pool, 0, w, h, w * 4, WL_SHM_FORMAT_ARGB8888);
	xdg_toplevel_icon_v1_add_buffer(icon, surface.native.wl_buffer, 1);
	if (win.src.xdg_toplevel) xdg_toplevel_icon_manager_v1_set_icon(ctx.icon_manager, win.src.xdg_toplevel, icon);
	if (win.src.role.icon) xdg_toplevel_icon_v1_destroy(win.src.role.icon);
	if (win.src.role.icon_surface) win.src.role.icon_surface.destroy();
	win.src.role.icon = icon;
	win.src.role.icon_surface = surface;
	return true;
}

fn void window_set_max_size(GfxWindow* win, GfxSize size)
{
	win.src.role.max_size = size;
	if (win.src.xdg_toplevel) xdg_toplevel_set_max_size(win.src.xdg_toplevel, ...size);
}

fn void window_set_min_size(GfxWindow* win, GfxSize size)
{
	win.src.role.min_size = size;
	if (win.src.xdg_toplevel) xdg_toplevel_set_min_size(win.src.xdg_toplevel, ...size);
}

fn void window_set_mouse_passthrough(GfxWindow* win, bool passthrough) {}

fn void window_set_mouse_platform(GfxWindow* win, GfxMouse* mouse)
{
	// Applied when the pointer enters.
	if (ctx.mouse_owner != win) return;
	GfxSurface* surface = (GfxSurface*)mouse;
	wl_pointer_set_cursor(ctx.wl_pointer, ctx.mouse_enter_serial, ctx.cursor_surface, ...surface.native.hotspot);
	wl_surface_attach(ctx.cursor_surface, surface.native.wl_buffer, 0, 0);
	wl_surface_damage(ctx.cursor_surface, 0, 0, ...surface.size);
	wl_surface_commit(ctx.cursor_surface);
}

fn void window_set_name(GfxWindow* win, String name)
{
	String title = name.copy(mem);
	free(win.src.role.title);
	win.src.role.title = title;
	if (win.src.xdg_toplevel) @pool()
	{
		xdg_toplevel_set_title(win.src.xdg_toplevel, title.zstr_copy(tmem));
	};
}

fn void window_set_opacity(GfxWindow* win, float opacity) {}

fn void window_set_raw_mouse_mode_platform(GfxWindow* win, bool state)
{
	if (!ctx.relative_pointer_manager) return;

	if (!ctx.wl_pointer || !gfx::_raw_mouse_enabled())
	{
		if (ctx.relative_pointer) zwp_relative_pointer_v1_destroy(ctx.relative_pointer);
		ctx.relative_pointer = null;
		return;
	}
	if (ctx.relative_pointer) return;

	ctx.relative_pointer = zwp_relative_pointer_manager_v1_get_relative_pointer(ctx.relative_pointer_manager, ctx.wl_pointer);
	static ZwpRelativePointerV1Listener listener = { .relative_motion = &_rel_pointer_motion_cb };
	zwp_relative_pointer_v1_add_listener(ctx.relative_pointer, &listener, null);
}

fn void window_show_platform(GfxWindow* win)
{
	win.internal.flags.hide = false;
	if (!_has_role(win))
	{
		// A surface can't get a role while it has a buffer.
		wl_surface_attach(win.src.surface, null, 0, 0);
		wl_surface_commit(win.src.surface);
		if (catch _create_role(win)) return;
	}
	if (win.src.xdg_surface)
	{
		xdg_surface_set_window_geometry(win.src.xdg_surface, 0, 0, ...win.size);
	}
	if (!win.internal.flags.transparent) _window_set_opaque(win);
	wl_surface_commit(win.src.surface);
	if (!_wait_for_configure(win)) return;
	// invoke repaint on show, user would expect this, otherwise win.show()
	// doesn't show the window unless/after a blit occurs
	gfx::_window_refresh_callback(win, { 0, 0, ...win.size });
}

// Window - opengl

fn void? window_init_opengl_context_platform(GfxWindow* win, GfxGlContext* context, GfxGlHints* hints)
{
	egl::init_window_context(win, (GfxEglContext*)context, hints, ctx.wl_display)!;
	win.src.backing = { .opengl };
	gfx::_window_set_opengl_swap_interval(win, 0);
}

fn void window_make_current_opengl_context(GfxWindow* win)
{
	egl::set_current_window(win);
}

fn void window_opengl_swap_buffers(GfxWindow* win)
{
	egl::swap_window_buffers(win);
}

fn void window_release_opengl_context_platform(GfxWindow* win, GfxGlContext* ctx)
{
	egl::destroy_context_in_window((GfxEglContext*)ctx, null);
	win.src.ctx.native = null;
}

fn void? window_set_opengl_swap_interval(GfxWindow* win, int swap_interval)
{
	return egl::set_swap_interval(win, swap_interval);
}

// Vulkan

fn VkSurfaceKHR? window_create_vulkan_surface(GfxWindow* win, VkInstance instance) @private
{
	VkSurfaceKHR surface;
	VkCreateSurfaceKHRProc proc = (VkCreateSurfaceKHRProc)gfx::_get_instance_proc_vulkan(instance, "vkCreateWaylandSurfaceKHR");
	if (!proc) return gfx::VULKAN_NOT_LOADED~;
	VkWaylandSurfaceCreateInfoKHR create_info = {
		.sType = gfx::VK_STRUCTURE_TYPE_WAYLAND_SURFACE_CREATE_INFO_KHR,
		.display = ctx.wl_display,
		.surface = win.src.surface
	};
	if (proc(instance, &create_info, null, &surface)) return gfx::SURFACE_CREATION_FAILED~;
	win.src.has_swapchain = true;
	return surface;
}

// Window WGPU

fn WGPUSurface? window_create_wgpu_surface(GfxWindow* window, WGPUInstance instance)
{
	WgpuSurfaceSourceWaylandSurface from_wl;
	from_wl.chain.next = null;
	from_wl.chain.sType = gfx::WGPU_STYPE_SURFACE_SOURCE_WAYLAND_SURFACE;
	from_wl.display = ctx.wl_display;
	from_wl.surface = window.src.surface;
	WgpuSurfaceDescriptor surface_desc;
	surface_desc.nextInChain = (WgpuChainedStruct*)&from_wl;
	WGPUSurface surface = gfx::wgpuInstanceCreateSurface(instance, &surface_desc) ?: gfx::SURFACE_CREATION_FAILED~!;
	window.src.has_swapchain = true;
	return surface;
}

// --- Clipboard

fn GfxDataTransfer? read_clipboard(Allocator allocator, GfxDataTransferType type)
{
	if (type != TEXT) return gfx::CLIPBOARD_DID_NOT_CONTAIN_TYPE~;
	if (_owns_selection()) return gfx::_read_own_clipboard(allocator);

	WlSelectionPaste paste = _start_paste()!;
	defer _end_paste(&paste);
	Clock start = clock::now();
	Posix_pollfd readable = { .fd = paste.fd, .events = os::POLLIN };
	while (!_continue_paste(&paste)!)
	{
		long remaining_ms = gfx::READ_CLIPBOARD_TIMEOUT_MS - start.to_now().to_ms();
		if (remaining_ms <= 0) return gfx::CLIPBOARD_COULD_NOT_BE_OPENED~;
		os::poll(&readable, 1, (CInt)remaining_ms);
	}
	return gfx::_pasted_text(paste.bytes.array_view(), allocator);
}

fn void? request_clipboard()
{
	gfx::_clear_clipboard_reply();
	_end_paste(&ctx.selection_paste);
	if (_owns_selection())
	{
		gfx::@set_clipboard_reply(gfx::_read_own_clipboard(mem));
		return;
	}
	WlSelectionPaste? paste = _start_paste();
	if (catch err = paste)
	{
		gfx::@set_clipboard_reply(err~);
		return;
	}
	ctx.selection_paste = paste;
}

fn bool _owns_selection() @local
{
	if (!ctx.selection_source) return false;
	if (ctx.selection_sync || !ctx.selection_offer) return true;
	WlDataOfferData* offer_data = wl_proxy_get_user_data(ctx.selection_offer);
	return !offer_data || offer_data.is_own;
}

fn WlSelectionPaste? _start_paste() @local
{
	if (!ctx.selection_offer) return gfx::CLIPBOARD_DID_NOT_CONTAIN_TYPE~;
	WlDataOfferData* offer_data = wl_proxy_get_user_data(ctx.selection_offer);
	if (!offer_data || !offer_data.text_mime) return gfx::CLIPBOARD_DID_NOT_CONTAIN_TYPE~;

	int[2] pipe;
	if (posix::pipe(&pipe) < 0) return gfx::CLIPBOARD_COULD_NOT_BE_OPENED~;
	defer libc::close(pipe[1]);
	if (catch ((NativeSocket)pipe[0]).set_non_blocking(true))
	{
		libc::close(pipe[0]);
		return gfx::CLIPBOARD_COULD_NOT_BE_OPENED~;
	}
	wl_data_offer_receive(ctx.selection_offer, offer_data.text_mime, pipe[1]);
	wl_display_flush(ctx.wl_display);

	WlSelectionPaste paste = { .is_active = true, .fd = pipe[0], .last_progress = clock::now() };
	paste.bytes.init(mem);
	return paste;
}

<*
 Read what the owner of the clipboard has sent so far, without waiting for more.

 @return "True when everything has arrived"
*>
fn bool? _continue_paste(WlSelectionPaste* paste) @local
{
	char[4096] buffer;
	sz received;
	while (received < MAX_BYTES_PER_POLL)
	{
		sz count = libc::read(paste.fd, &buffer, buffer.len);
		if (count == 0) return true;
		if (count < 0)
		{
			if (libc::errno() == EAGAIN || libc::errno() == EINTR) break;
			return gfx::CLIPBOARD_COULD_NOT_BE_OPENED~;
		}
		paste.bytes.push_all(buffer[:count]);
		paste.last_progress = clock::now();
		received += count;
	}
	return false;
}

fn void _end_paste(WlSelectionPaste* paste) @local
{
	if (!paste.is_active) return;
	libc::close(paste.fd);
	paste.bytes.free();
	*paste = {};
}

fn void _continue_requested_paste() @local
{
	WlSelectionPaste* paste = &ctx.selection_paste;
	if (!paste.is_active) return;
	bool? is_complete = _continue_paste(paste);
	if (catch err = is_complete)
	{
		gfx::@set_clipboard_reply(err~);
	}
	else if (is_complete)
	{
		gfx::@set_clipboard_reply(gfx::_pasted_text(paste.bytes.array_view(), mem));
	}
	else if (!gfx::_transfer_ms_left(paste.last_progress))
	{
		gfx::@set_clipboard_reply(gfx::CLIPBOARD_COULD_NOT_BE_OPENED~);
	}
	else
	{
		return;
	}
	_end_paste(paste);
}

fn void? write_clipboard(GfxDataTransfer* data) => @pool()
{
	if (!ctx.data_device || !ctx.kb_owner) return gfx::CLIPBOARD_COULD_NOT_BE_OPENED~;

	WlProxy* source = wl_data_device_manager_create_data_source(ctx.data_device_manager);
	if (!source) return gfx::CLIPBOARD_COULD_NOT_BE_OPENED~;

	static WlDataSourceListener listener = {
		.target = &_data_source_nothing_string_cb,
		.action = &_data_source_nothing_uint_cb,
		.dnd_drop_performed = &_data_source_nothing_cb,
		.dnd_finished = &_data_source_nothing_cb,
		.send = &_data_source_send_cb,
		.cancelled = &_data_source_cancelled_cb
	};

	wl_data_source_add_listener(source, &listener, null);
	wl_data_source_offer(source, "text/plain;charset=utf-8");
	wl_data_source_offer(source, "text/plain");
	wl_data_source_offer(source, "UTF8_STRING");
	wl_data_source_offer(source, string::tformat_zstr(OWN_SELECTION_MIME, posix::getpid()));

	// The old source is destroyed last, or a clipboard manager may restore its content.
	wl_data_device_set_selection(ctx.data_device, source, ctx.input_serial);
	if (ctx.selection_source) wl_data_source_destroy(ctx.selection_source);
	ctx.selection_source = source;
	_wl_data_offer_destroy_with_data(ctx.selection_offer);
	ctx.selection_offer = null;

	static WlCallbackListener sync_listener = { .done = &_selection_sync_done_cb };
	if (ctx.selection_sync) wl_callback_destroy(ctx.selection_sync);
	ctx.selection_sync = wl_display_sync(ctx.wl_display);
	wl_callback_add_listener(ctx.selection_sync, &sync_listener, null);

	if (gfx::_gfx.unix_clipboard) free(gfx::_gfx.unix_clipboard);
	sz length = data.text.len;
	gfx::_gfx.unix_clipboard = mem::new_with_padding(GfxDataTransfer, length + 1);
	char* data_ptr = (char*)gfx::_gfx.unix_clipboard + GfxDataTransfer::size;
	data_ptr[:length] = data.text[..];
	gfx::_gfx.unix_clipboard.text = (String)data_ptr[:length];
	gfx::_gfx.unix_clipboard.type = TEXT;
}

// --- GfxSurface

fn void? surface_init(GfxSurface* surface, void* data, int w, int h, GfxFormat format, GfxWindow* window)
{
	surface.data = data;
	surface.size = { w, h };
	surface.format = format;

	int size = w * h * 4;
	int fd = _create_shm_file((sz)size);
	if (fd < 0) return gfx::SURFACE_CREATION_FAILED~;
	defer catch surface.release();
	surface.native.pool = wl_shm_create_pool(ctx.shm, fd, (int)size);
	surface.native.buffer = posix::mmap(null, (usz)size, posix::PROT_READ | posix::PROT_WRITE, posix::MAP_SHARED, fd, 0);
	surface.native.fd = fd;
	surface.native.format = BGRA8;

	if (surface.native.buffer == posix::MAP_FAILED)
	{
		surface.native.buffer = null;
		return gfx::SURFACE_CREATION_FAILED~;
	}
}

fn void surface_release(GfxSurface* surface)
{
	if (!surface.data) return;
	if (surface.native.wl_buffer)
	{
		wl_buffer_destroy(surface.native.wl_buffer);
		surface.native.wl_buffer = null;
	}
	if (surface.native.pool) wl_shm_pool_destroy(surface.native.pool);
	if (surface.native.fd) libc::close(surface.native.fd);
	if (surface.native.buffer) posix::munmap(surface.native.buffer, (usz)(surface.size.x * surface.size.y * 4));
	*surface = {};
}

// --- Vulkan

fn bool get_vulkan_physical_device_presentation_support(VkInstance instance, VkPhysicalDevice physical_device, uint queue_family_index)
{
	VkGetPhysicalDeviceWaylandPresentationSupportKHRProc raw = gfx::_get_instance_proc_vulkan(instance, "vkGetPhysicalDeviceWaylandPresentationSupportKHR");
	return raw && raw(physical_device, queue_family_index, ctx.wl_display) != 0;
}

// --- Opengl

fn void* get_current_opengl_context() => egl::get_current_context();

fn void? load_opengl()
{
	// Wayland only ever renders through EGL; "OpenGL" here just means EGL is ready.
	return gfx::load_egl();
}

fn bool opengl_extension_is_supported_platform(String extension)
{
	return gfx::egl_extension_is_supported(extension);
}

// --- Keys

fn void init_keycodes_platform()
{
	gfx::_init_unix_keycodes();
}

fn GfxKey physical_to_mapped_key(GfxKey key)
{
	if (!ctx.xkb_state) return key;
	// The api keycode is already an XKB keycode, only the evdev codes of the events need the offset of 8.
	XkbKeycode kc = key.to_api();
	// Level 0 is the key without modifiers, in the layout that is active.
	XkbKeysym* syms;
	XkbKeysym sym = 0;
	uint layout = xkb_state_key_get_layout(ctx.xkb_state, kc);
	if (xkb_keymap_key_get_syms_by_level(ctx.keymap, kc, layout, 0, &syms) == 1) sym = syms[0];
	// Only printable ASCII is a mapped key: a GfxKey above 127 is a special key.
	if (sym >= 32 && sym < 128) return (GfxKey)sym;

	switch (sym)
	{
		case XKB_KEY_BACK_SPACE:    return BACK_SPACE;
		case XKB_KEY_TAB:           return TAB;
		case XKB_KEY_RETURN:        return ENTER;
		case XKB_KEY_ESCAPE:        return ESCAPE;
		case XKB_KEY_DELETE:        return DELETE;
		case XKB_KEY_F1:            return F1;
		case XKB_KEY_F2:            return F2;
		case XKB_KEY_F3:            return F3;
		case XKB_KEY_F4:            return F4;
		case XKB_KEY_F5:            return F5;
		case XKB_KEY_F6:            return F6;
		case XKB_KEY_F7:            return F7;
		case XKB_KEY_F8:            return F8;
		case XKB_KEY_F9:            return F9;
		case XKB_KEY_F10:           return F10;
		case XKB_KEY_F11:           return F11;
		case XKB_KEY_F12:           return F12;
		case XKB_KEY_F13:           return F13;
		case XKB_KEY_F14:           return F14;
		case XKB_KEY_F15:           return F15;
		case XKB_KEY_F16:           return F16;
		case XKB_KEY_F17:           return F17;
		case XKB_KEY_F18:           return F18;
		case XKB_KEY_F19:           return F19;
		case XKB_KEY_F20:           return F20;
		case XKB_KEY_F21:           return F21;
		case XKB_KEY_F22:           return F22;
		case XKB_KEY_F23:           return F23;
		case XKB_KEY_F24:           return F24;
		case XKB_KEY_F25:           return F25;
		case XKB_KEY_SHIFT_L:       return SHIFT_L;
		case XKB_KEY_SHIFT_R:       return SHIFT_R;
		case XKB_KEY_CONTROL_L:     return CONTROL_L;
		case XKB_KEY_CONTROL_R:     return CONTROL_R;
		case XKB_KEY_ALT_L:         return ALT_L;
		case XKB_KEY_ALT_R:         return ALT_R;
		case XKB_KEY_SUPER_L:       return SUPER_L;
		case XKB_KEY_SUPER_R:       return SUPER_R;
		case XKB_KEY_CAPS_LOCK:     return CAPS_LOCK;
		case XKB_KEY_NUM_LOCK:      return NUM_LOCK;
		case XKB_KEY_SCROLL_LOCK:   return SCROLL_LOCK;
		case XKB_KEY_UP:            return UP;
		case XKB_KEY_DOWN:          return DOWN;
		case XKB_KEY_LEFT:          return LEFT;
		case XKB_KEY_RIGHT:         return RIGHT;
		case XKB_KEY_HOME:          return HOME;
		case XKB_KEY_END:           return END;
		case XKB_KEY_PAGE_UP:       return PAGE_UP;
		case XKB_KEY_PAGE_DOWN:     return PAGE_DOWN;
		case XKB_KEY_INSERT:        return INSERT;
		case XKB_KEY_MENU:          return MENU;
		case XKB_KEY_PRINT:         return PRINT_SCREEN;
		case XKB_KEY_PAUSE:         return PAUSE;
		default: break;
	}
	return key;
}


// --- Helpers

fn void _init_base_surface(GfxWindow* win) @local
{
	win.src.surface = wl_compositor_create_surface(ctx.compositor);
	static WlSurfaceListener listener = {
		.enter = &_surface_enter_cb,
		.leave = &_surface_leave_cb,
		.preferred_buffer_scale = &_surface_pref_scale_cb,
		.preferred_buffer_transform = &_surface_pref_transform_cb
	};
	wl_surface_add_listener(win.src.surface, &listener, win);
	wl_surface_set_user_data(win.src.surface, win);
}

fn bool _has_role(GfxWindow* win) @local => win.src.xdg_surface || win.src.layer_surface;

<*
 Create the xdg or layer surface that lets the window be shown. It takes effect at the next commit.

 @param [&inout] win
*>
fn void? _create_role(GfxWindow* win) @local
{
	if (win.src.role.is_layer) return _bind_layer_shell(win);
	_bind_xdg_shell(win);
}

fn void _destroy_role(GfxWindow* win) @local
{
	if (win.src.layer_surface) zwlr_layer_surface_v1_destroy(win.src.layer_surface);
	if (win.src.decoration) zxdg_toplevel_decoration_v1_destroy(win.src.decoration);
	if (win.src.xdg_toplevel) xdg_toplevel_destroy(win.src.xdg_toplevel);
	if (win.src.xdg_surface) xdg_surface_destroy(win.src.xdg_surface);
	win.src.layer_surface = null;
	win.src.decoration = null;
	win.src.xdg_toplevel = null;
	win.src.xdg_surface = null;
	win.src.configured = false;
	win.src.minimized = false;
}

fn void _bind_xdg_shell(GfxWindow* win) @local => @pool()
{
	GfxWaylandRole* role = &win.src.role;
	win.src.xdg_surface = xdg_wm_base_get_xdg_surface(ctx.xdg_wm_base, win.src.surface);
	static XdgSurfaceListener surface_listener = { .configure = &_xdg_surface_conf_cb };

	xdg_surface_add_listener(win.src.xdg_surface, &surface_listener, win);
	xdg_wm_base_set_user_data(ctx.xdg_wm_base, win);

	win.src.xdg_toplevel = xdg_surface_get_toplevel(win.src.xdg_surface);
	xdg_toplevel_set_app_id(win.src.xdg_toplevel, role.app_id.zstr_copy(tmem));
	if (role.title) xdg_toplevel_set_title(win.src.xdg_toplevel, role.title.zstr_copy(tmem));
	if (role.min_size != {}) xdg_toplevel_set_min_size(win.src.xdg_toplevel, ...role.min_size);
	if (role.max_size != {}) xdg_toplevel_set_max_size(win.src.xdg_toplevel, ...role.max_size);
	// Requested before the first surface commit so the compositor can include it in the first configure.
	if (win.internal.flags.maximize) xdg_toplevel_set_maximized(win.src.xdg_toplevel);
	if (win.internal.flags.fullscreen) xdg_toplevel_set_fullscreen(win.src.xdg_toplevel, null);
	xdg_surface_set_window_geometry(win.src.xdg_surface, 0, 0, win.width, win.height);

	static XdgToplevelListener toplevel_listener = { .configure = &_xdg_toplevel_conf_cb, .close = &_xdg_toplevel_close_cb };

	xdg_toplevel_add_listener(win.src.xdg_toplevel, &toplevel_listener, win);

	if (ctx.decoration_manager)
	{
		uint decoration_mode = ZXDG_TOPLEVEL_DECORATION_V1_MODE_SERVER_SIDE;
		win.src.decoration = zxdg_decoration_manager_v1_get_toplevel_decoration(ctx.decoration_manager, win.src.xdg_toplevel);
		static ZxdgToplevelDecorationV1Listener decoration_listener = { .configure = &_xdg_dec_conf_cb };

		zxdg_toplevel_decoration_v1_add_listener(win.src.decoration, &decoration_listener, win);
		if (win.internal.flags.no_border) decoration_mode = ZXDG_TOPLEVEL_DECORATION_V1_MODE_CLIENT_SIDE;
		zxdg_toplevel_decoration_v1_set_mode(win.src.decoration, decoration_mode);
	}

	if (ctx.icon_manager) xdg_toplevel_icon_manager_v1_set_icon(ctx.icon_manager, win.src.xdg_toplevel, role.icon);
}

fn void? _init_graphics_and_show(GfxWindow* win, GfxWindowFlags flags) @local
{
	if (!win.internal.flags.transparent) _window_set_opaque(win);

	if (flags.maximize) win.internal.old_bounds = win.bounds;
	wl_surface_commit(win.src.surface);

	if (!_wait_for_configure(win)) return gfx::SURFACE_CREATION_FAILED~;
	GfxWindowFlags runtime_flags = flags;
	runtime_flags.maximize = false;
	gfx::_window_set_flags(win, runtime_flags, {});
	win.internal.flags = flags;
	win.src.backing = {};
	if (flags.open_gl) win.create_opengl_context(gfx::get_global_opengl_hints())!;
	if (flags.egl) egl::create_context(win, gfx::get_global_opengl_hints())!;
	if (!flags.open_gl && !flags.egl)
	{
		sz blank_size = (sz)win.width * win.height * 3;
		char* blank = calloc(blank_size);
		GfxSurface* blank_surface = gfx::create_surface(blank, ...win.size, BGR8, win)!;
		win.blit_surface(blank_surface);
		free(blank);
		blank_surface.destroy();
	}
}

fn void _layer_surface_conf_cb(void* data, WlProxy* layer_surface, uint serial, uint width, uint height) @local
{
	zwlr_layer_surface_v1_ack_configure(layer_surface, serial);
	GfxWindow* win = data;
	if (!win) return;
	win.src.configured = true;

	int new_w = width != 0 ? (int)width : win.width;
	int new_h = height != 0 ? (int)height : win.height;
	if (win.width != new_w || win.height != new_h)
	{
		win.size = { new_w, new_h };
		win.src.size = win.size;
		if (win.src.ctx.egl && win.src.ctx.egl.egl_window)
		{
			wl_egl_window_resize(win.src.ctx.egl.egl_window, new_w, new_h, 0, 0);
		}
		gfx::_window_resized_callback(win, win.size);
		if (win.internal.is_collected) return;
		if (!(win.internal.flags.transparent)) _window_set_opaque(win);
		gfx::_window_refresh_callback(win, { 0, 0, ...win.size });
	}
}

fn void _layer_surface_closed_cb(void* data, WlProxy* layer_surface) @local
{
	GfxWindow* win = data;
	if (win && !win.internal.should_close) gfx::_window_close_callback(win);
}

fn void? _bind_layer_shell(GfxWindow* win) @local => @pool()
{
	WlLayerConfig* config = &win.src.role.layer;
	if (!ctx.layer_shell) return gfx::WAYLAND_LAYER_SHELL_NOT_SUPPORTED~;

	WlProxy* wl_output = null;
	if (config.monitor && config.monitor.node)
	{
		wl_output = config.monitor.node.output;
	}

	ZString ns = config.namespace.zstr_copy(tmem);
	win.src.layer_surface = zwlr_layer_shell_v1_get_layer_surface(ctx.layer_shell,
		win.src.surface, wl_output, (uint)config.layer, ns);

	if (!win.src.layer_surface) return gfx::SURFACE_CREATION_FAILED~;

	static ZwlrLayerSurfaceV1Listener layer_listener = {
		.configure = &_layer_surface_conf_cb,
		.closed = &_layer_surface_closed_cb
	};
	zwlr_layer_surface_v1_add_listener(win.src.layer_surface, &layer_listener, win);

	_update_layer(win);
}

fn void _toggle_maximized(GfxWindow* win, bool maximized) @local
{
	if (!win.src.xdg_toplevel) return;
	if (maximized)
	{
		xdg_toplevel_set_maximized(win.src.xdg_toplevel);
	}
	else
	{
		xdg_toplevel_unset_maximized(win.src.xdg_toplevel);
	}
}

fn int _anonymous_shm_open() @local
{
	for (int i = 0; i < 100; i++) @pool()
	{
		ZString filename = (ZString)string::tformat("/c3gfx-wayland-%x\0\0", rand(0xFFFFFFF));
		int fd = libc::shm_open(filename, libc::O_RDWR | libc::O_CREAT | libc::O_EXCL, 384);
		if (fd >= 0)
		{
			libc::shm_unlink(filename);
			return fd;
		}
	};
	return -1;
}

fn XkbKeysym _compose_symbol(XkbKeysym sym) @local
{
	XkbComposeState* compose_state = ctx.compose_state;
	if (sym == XKB_KEY_NO_SYMBOL || !compose_state) return sym;
	if (xkb_compose_state_feed(compose_state, sym) != XKB_COMPOSE_FEED_ACCEPTED) return sym;
	switch (xkb_compose_state_get_status(compose_state))
	{
		case XKB_COMPOSE_COMPOSED:
			return xkb_compose_state_get_one_sym(compose_state);
		case XKB_COMPOSE_COMPOSING:
		case XKB_COMPOSE_CANCELLED:
			return XKB_KEY_NO_SYMBOL;
		default:
			return sym;	
	}
}

fn void _create_outputs(WlProxy* registry, uint id) @local => @pool()
{
	// wl_output name/description events require version 4+.
	// If wl_seat hasn't been bound yet (compositor announced wl_output first), fall back to
	// version 4 instead of calling wl_proxy_get_version(null), which would crash.
	uint fallback_version = 4;
	WlProxy* output = wl_registry_bind(registry, id, &wlOutputInterface, ctx.seat ? wl_proxy_get_version(ctx.seat) : fallback_version);
	if (!output) return;

	GfxMonitor mon;
	ZString s = string::tformat_zstr("monitor-%02d", gfx::_gfx.monitors.count);
	mem::copy(&mon.name, s, s.len() + 1);

	mon.scale = (Vec2)1;
	mon.pixel_ratio = 1.0f;

	GfxMonitorNode* node = gfx::_monitor_add(&mon);
	node.disconnected = true;
	node.id = id;
	node.output = output;

	wl_output_set_user_data(output, node);

	static WlOutputListener wl_output_listener =
	{
		.geometry = &_output_set_geometry_cb,
		.mode = &_output_handle_mode_cb,
		.done = &_output_handle_done_cb,
		.scale = &_output_set_scale_cb,
		.name = &_output_set_name_cb,
		.description = &_output_desc_cb
	};

	wl_output_add_listener(output, &wl_output_listener, node);

	if (!ctx.xdg_output_manager) return;

	node.xdg_output = zxdg_output_manager_v1_get_xdg_output(ctx.xdg_output_manager, node.output);
	
	static ZxdgOutputV1Listener xdg_output_listener = {
		.name = &_xdg_output_nothing_string_cb,
		.done = &_xdg_output_nothing_cb, 
		.description = &_xdg_output_nothing_string_cb,
		.logical_position = &_xdg_output_logical_pos_cb, 
		.logical_size = &_xdg_output_logical_size_cb
	};

	zxdg_output_v1_add_listener(node.xdg_output, &xdg_output_listener, node);
}


fn int _create_shm_file(sz size) @local
{
	int fd = _anonymous_shm_open();
	if (fd < 0) return fd;
	if (libc::ftruncate(fd, size) < 0)
	{
		libc::close(fd);
		return -1;
	}
	return fd;
}

fn void _send_key_event(uint key) @local
{
	if (!ctx.kb_owner || !ctx.xkb_state) return;
	XkbKeysym* keysyms;
	if (xkb_state_key_get_syms(ctx.xkb_state, key + 8, &keysyms) == 1)
	{
		XkbKeysym keysym = _compose_symbol(keysyms[0]);
		uint codepoint = xkb_keysym_to_utf32(keysym);
		if (codepoint != 0 && ctx.kb_owner) gfx::_key_char_callback(ctx.kb_owner, codepoint);
	}
}

fn void _window_set_opaque(GfxWindow* win) @local
{
	WlProxy* region = wl_compositor_create_region(ctx.compositor);
	if (!region) return;
	wl_region_add(region, 0, 0, win.width, win.height);
	wl_surface_set_opaque_region(win.src.surface, region);
	wl_region_destroy(region);
}

struct WlDataOfferData
{
	GfxDataTransferType type;
	bool is_own;
	ZString text_mime;
}

fn void _wl_data_offer_destroy_with_data(WlProxy* offer) @local
{
	if (!offer) return;
	WlDataOfferData* offer_data = wl_proxy_get_user_data(offer);
	if (offer_data) free(offer_data);
	wl_data_offer_destroy(offer);
}

// wl callbacks
fn void _data_device_data_offer_cb(void* data, WlProxy* device, WlProxy* offer) @local
{
	WlDataOfferData* offer_data = mem::new(WlDataOfferData);
	*offer_data = { .type = NONE };
	static WlDataOfferListener listener = {
		.offer = &_data_offer_string_cb,
		.source_actions = &_data_offer_nothing_uint_cb,
		.action = &_data_offer_nothing_uint_cb
	};
	wl_data_offer_add_listener(offer, &listener, offer_data);
}

fn void _data_offer_string_cb(void* data, WlProxy* offer, ZString s) @local => @pool()
{
	WlDataOfferData* offer_data = data;
	if (!s || !offer_data) return;
	String mime = s.str_view();
	switch (mime)
	{
		case "text/uri-list":
			offer_data.type = FILE;
		case "text/plain;charset=utf-8":
			offer_data.text_mime = "text/plain;charset=utf-8";
		case "text/plain":
			if (!offer_data.text_mime) offer_data.text_mime = "text/plain";
		case "UTF8_STRING":
			if (!offer_data.text_mime) offer_data.text_mime = "UTF8_STRING";
		default:
			if (mime == string::tformat(OWN_SELECTION_MIME, posix::getpid())) offer_data.is_own = true;
	}
	if (offer_data.type == NONE && offer_data.text_mime) offer_data.type = TEXT;
}

fn void _data_device_enter_cb(void* data, WlProxy* device, uint serial, WlProxy* surface, WlFixed x, WlFixed y, WlProxy* offer) @local
{
	GfxWindow* win = surface ? wl_surface_get_user_data(surface) : null;

	WlDataOfferData* offer_data = offer ? wl_proxy_get_user_data(offer) : null;
	GfxDataTransferType type = offer_data ? offer_data.type : NONE;
	GfxPoint pos = { (int)x.to_double(), (int)y.to_double() };

	if (offer && win && win.internal.flags.allow_dnd && type != NONE)
	{
		ctx.dnd_win = win;
		ctx.dnd_offer = offer;
		ctx.dnd_serial = serial;
		if (wl_proxy_get_version(offer) >= 3)
		{
			wl_data_offer_set_actions(offer, 1 /* COPY */, 1 /* COPY */);
		}
		ZString mime = type == FILE ? "text/uri-list" : "text/plain;charset=utf-8";
		wl_data_offer_accept(offer, serial, mime);
		gfx::_mouse_motion_callback(win, pos);
		gfx::_data_drag_callback(win, type, ENTER, pos);
		return;
	}
	if (offer)
	{
		wl_data_offer_accept(offer, serial, null);
		if (wl_proxy_get_version(offer) >= 3)
		{
			wl_data_offer_set_actions(offer, 0 /* NONE */, 0 /* NONE */);
		}
		_wl_data_offer_destroy_with_data(offer);
	}
}

fn void _data_device_motion_cb(void* data, WlProxy* device, uint time, WlFixed x, WlFixed y) @local
{
	GfxWindow* win = ctx.dnd_win;
	WlProxy* offer = ctx.dnd_offer;
	if (!win || !offer) return;

	WlDataOfferData* offer_data = wl_proxy_get_user_data(offer);
	GfxDataTransferType type = offer_data ? offer_data.type : NONE;
	GfxPoint pos = { (int)x.to_double(), (int)y.to_double() };
	gfx::_mouse_motion_callback(win, pos);
	gfx::_data_drag_callback(win, type, MOVE, pos);
}

fn void _data_device_leave_cb(void* data, WlProxy* device) @local
{
	GfxWindow* win = ctx.dnd_win;
	WlProxy* offer = ctx.dnd_offer;
	ctx.dnd_win = null;
	ctx.dnd_offer = null;
	if (win && offer)
	{
		WlDataOfferData* offer_data = wl_proxy_get_user_data(offer);
		GfxDataTransferType type = offer_data ? offer_data.type : NONE;
		gfx::_data_drag_callback(win, type, EXIT, win.internal.last_mouse);
	}
	if (offer) _wl_data_offer_destroy_with_data(offer);
}

fn void _data_device_drop_cb(void* data, WlProxy* device) @local => @pool()
{
	GfxWindow* win = ctx.dnd_win;
	WlProxy* offer = ctx.dnd_offer;
	ctx.dnd_win = null;
	ctx.dnd_offer = null;

	if (!offer || !win) return;

	WlDataOfferData* offer_data = wl_proxy_get_user_data(offer);
	GfxDataTransferType drop_type = offer_data ? offer_data.type : NONE;
	defer _wl_data_offer_destroy_with_data(offer);
	if (drop_type == NONE) return;

	int[2] pfds;
	if (posix::pipe(&pfds) < 0) return;

	ZString mime = drop_type == FILE ? "text/uri-list" : "text/plain;charset=utf-8";
	wl_data_offer_receive(offer, mime, pfds[1]);
	libc::close(pfds[1]);
	defer libc::close(pfds[0]);
	wl_display_flush(ctx.wl_display);

	List{char} bytes;
	bytes.init(tmem);
	char[1024] buf;
	Posix_pollfd pfd = { .fd = pfds[0], .events = os::POLLIN };

	while (os::poll(&pfd, 1, 100) > 0)
	{
		if (pfd.revents & os::POLLIN == 0) break;
		sz n = libc::read(pfds[0], &buf, buf.len);
		if (n == 0) break;
		if (n < 0) return;
		bytes.push_all(buf[:n]);
		if (bytes.len() > 64 * mem::MB) return;
	}
	if (drop_type == FILE)
	{
		gfx::_drop_url_data(win, bytes.array_view());
	}
	else
	{
		gfx::_data_drop_callback(win, bytes.array_view(), TEXT);
	}
	if (wl_proxy_get_version(offer) >= 3) wl_data_offer_finish(offer);
}

fn void _data_device_nothing_cb(void* data, WlProxy* device) @local {}
fn void _data_offer_nothing_uint_cb(void* data, WlProxy* offer, uint u) @local {}
fn void _data_source_nothing_cb(void* data, WlProxy* source) @local {}
fn void _data_source_nothing_string_cb(void* data, WlProxy* source, ZString s) @local {}
fn void _data_source_nothing_uint_cb(void* data, WlProxy* source, uint u) @local {}
fn void _xdg_output_nothing_cb(void* data, WlProxy* xdg_output) @local {}
fn void _xdg_output_nothing_string_cb(void* data, WlProxy* xdg_output, ZString s) @local {}

fn void _seat_name_cb(void* data, WlProxy* seat, ZString name) @local {}
fn void _surface_leave_cb(void* data, WlProxy* surface, WlProxy* output) @local {}
fn void _surface_pref_scale_cb(void* data, WlProxy* surface, int scale) @local {}
fn void _surface_pref_transform_cb(void* data, WlProxy* surface, uint transform) @local {}
fn void _output_desc_cb(void* data, WlProxy* output, ZString description) @local {}
fn void _shm_format_cb(void* data, WlProxy* shm, uint format) @local {}


fn void _data_source_cancelled_cb(void* data, WlProxy* source) @local
{
	if (ctx.selection_source == source) ctx.selection_source = null;
	wl_data_source_destroy(source);
}

fn void _data_source_send_cb(void* data, WlProxy* source, ZString mime_type, int fd) @local
{
	bool is_text = mime_type && (mime_type.str_view().contains("text/plain") || mime_type.str_view() == "UTF8_STRING");
	if (!is_text || !@ok(((NativeSocket)fd).set_non_blocking(true)))
	{
		libc::close(fd);
		return;
	}
	String text = gfx::_gfx.unix_clipboard.text.copy(mem);
	ctx.selection_transfers.push({ .fd = fd, .text = text, .unsent = text, .last_progress = clock::now() });
	_continue_transfers();
}

<*
 Send as much copied text as the receivers can take without waiting for them.
*>
fn void _continue_transfers() @local
{
	if (!ctx.selection_transfers.len()) return;

	// The receiver may close the pipe before reading everything.
	Sigaction ignore = { .sa_handler = libc::SIG_IGN };
	Sigaction old;
	libc::sigaction(libc::SIGPIPE, &ignore, &old);
	defer libc::sigaction(libc::SIGPIPE, &old, null);

	foreach_r (idx, &transfer : ctx.selection_transfers)
	{
		bool is_closed;
		sz sent;
		while (transfer.unsent && sent < MAX_BYTES_PER_POLL)
		{
			String part = transfer.unsent[:min(transfer.unsent.len, MAX_BYTES_PER_POLL)];
			sz count = libc::write(transfer.fd, part, part.len);
			if (count < 0)
			{
				is_closed = libc::errno() != EAGAIN && libc::errno() != EINTR;
				break;
			}
			transfer.unsent = transfer.unsent[count..];
			transfer.last_progress = clock::now();
			sent += count;
		}
		bool is_hung = !gfx::_transfer_ms_left(transfer.last_progress);
		if (!transfer.unsent || is_closed || is_hung) _end_transfer(idx);
	}
}

fn void _end_transfer(sz idx) @local
{
	WlSelectionTransfer transfer = ctx.selection_transfers[idx];
	libc::close(transfer.fd);
	free(transfer.text);
	ctx.selection_transfers.remove_at(idx);
}

fn void _global_registry_cb(void* data, WlProxy* registry, uint id, ZString iface_str, uint version) @local
{
	String iface = iface_str.str_view();
	switch (iface)
	{
		case "wl_compositor":
			ctx.compositor = wl_registry_bind(registry, id, &wlCompositorInterface, 4);
		case "xdg_wm_base":
			ctx.xdg_wm_base = wl_registry_bind(registry, id, &xdgWmBaseInterface, 1);
		case zxdgDecorationManagerV1Interface.name.str_view():
			ctx.decoration_manager = wl_registry_bind(registry, id, &zxdgDecorationManagerV1Interface, 1);
		case zwpPointerConstraintsV1Interface.name.str_view():
			ctx.constraint_manager = wl_registry_bind(registry, id, &zwpPointerConstraintsV1Interface, 1);
		case zwpRelativePointerManagerV1Interface.name.str_view():
			ctx.relative_pointer_manager = wl_registry_bind(registry, id, &zwpRelativePointerManagerV1Interface, 1);
		case xdgToplevelIconManagerV1Interface.name.str_view():
			ctx.icon_manager = wl_registry_bind(registry, id, &xdgToplevelIconManagerV1Interface, 1);
		case "wl_shm":
			ctx.shm = wl_registry_bind(registry, id, &wlShmInterface, 1);
			static WlShmListener listener = { .format = &_shm_format_cb };
			wl_shm_add_listener(ctx.shm, &listener, data);
		case "wl_seat":
			ctx.seat = wl_registry_bind(registry, id, &wlSeatInterface, version < 4 ? 3 : 4);
			static WlSeatListener listener = { .capabilities = &_seat_capabilities_cb, .name = &_seat_name_cb };
			wl_seat_add_listener(ctx.seat, &listener, data);
		case zxdgOutputManagerV1Interface.name.str_view():
			ctx.xdg_output_manager = wl_registry_bind(registry, id, &zxdgOutputManagerV1Interface, 1);
		case "wl_output":
			_create_outputs(registry, id);
		case zwlrLayerShellV1Interface.name.str_view():
			ctx.layer_shell = wl_registry_bind(registry, id, &zwlrLayerShellV1Interface, version < 5 ? version : 5);
		case wpPointerWarpV1Interface.name.str_view():
			ctx.wp_pointer_warp = wl_registry_bind(registry, id, &wpPointerWarpV1Interface, 1);
		case "wl_data_device_manager":
			ctx.data_device_manager = wl_registry_bind(registry, id, &wlDataDeviceManagerInterface, version < 4 ? version : 4);
	}
}

fn void _global_registry_remove_cb(void* data, WlProxy* registry, uint id) @local
{
	GfxMonitorNode* prev = null;
	GfxMonitorNode* node = gfx::_gfx.monitors.list.head;
	while (node)
	{
		if (node.id == id)
		{
			gfx::_remove_monitor(node, prev);
			gfx::_monitor_callback(gfx::_gfx.root, &node.mon, false);
			gfx::_retire_monitor(node);
			return;
		}
		prev = node;
		node = node.next;
	}
}

fn void _keyboard_enter_cb(void* data, WlProxy* keyboard, uint serial, WlProxy* surface, WlArray* keys) @local
{
	if (!surface) return;
	GfxWindow* win = wl_surface_get_user_data(surface);
	ctx.kb_owner = win;
	ctx.input_serial = serial;

	if (win.src.minimized) win.src.minimized = false;
	gfx::_window_focus_callback(win, true);
}

fn void _keyboard_key_cb(void* data, WlProxy* keyboard, uint serial, uint time, uint key, uint state) @local
{
	ctx.input_serial = serial;
	GfxWindow* win = ctx.kb_owner;
	if (!win) return;
	GfxKey gfx_key = gfx::key_from_api(key + 8);

	bool caps_lock, num_lock, scroll_lock;
	if (ctx.xkb_state)
	{
		caps_lock = xkb_state_mod_name_is_active(ctx.xkb_state, "Lock", XKB_STATE_MODS_LOCKED) > 0;
		num_lock = xkb_state_mod_name_is_active(ctx.xkb_state, "Mod2", XKB_STATE_MODS_LOCKED) > 0;
		scroll_lock = xkb_state_led_name_is_active(ctx.xkb_state, "Scroll Lock") > 0;
	}
	gfx::_key_update_key_mods(win, caps_lock, num_lock, scroll_lock);
	ctx.last_key = state ? key : 0;
	ctx.last_key_time = clock::now() + time::ms(ctx.wl_repeat_info_delay);
	gfx::_key_callback(win, gfx_key, win.internal.mod, gfx::is_key_down(gfx_key) && state, !!state);

	if (state && ctx.kb_owner == win) _send_key_event(key);
}

fn void _keyboard_keymap_cb(void* data, WlProxy* keyboard, uint format, int fd, uint size) @local => @pool()
{
	if (format != XKB_KEYMAP_FORMAT_TEXT_V1)
	{
		libc::close(fd);
		return;
	}
	ZString keymap_string = (ZString)posix::mmap(null, size, posix::PROT_READ, posix::MAP_SHARED, fd, 0);
	xkb_keymap_unref(ctx.keymap);
	ctx.keymap = xkb_keymap_new_from_string(ctx.xkb_context, keymap_string, XKB_KEYMAP_FORMAT_TEXT_V1, XKB_KEYMAP_COMPILE_NO_FLAGS);
	posix::munmap(keymap_string, size);
	libc::close(fd);
	xkb_state_unref(ctx.xkb_state);
	ctx.xkb_state = xkb_state_new(ctx.keymap);

	String locale = env::tget_var("LC_ALL") ?? env::tget_var("LC_CTYPE") ?? env::tget_var("LANG") ?? "C";

	XkbComposeTable* compose_table = xkb_compose_table_new_from_locale(ctx.xkb_context, (ZString)locale, XKB_COMPOSE_COMPILE_NO_FLAGS);
	if (compose_table)
	{
		if (ctx.compose_state) xkb_compose_state_unref(ctx.compose_state);
		ctx.compose_state = xkb_compose_state_new(compose_table, XKB_COMPOSE_STATE_NO_FLAGS);
		xkb_compose_table_unref(compose_table);
	}
}

fn void _keyboard_leave_cb(void* data, WlProxy* keyboard, uint serial, WlProxy* surface) @local
{
	ctx.last_key = 0;
	if (!surface) return;
	GfxWindow* win = wl_surface_get_user_data(surface);
	if (ctx.kb_owner == win) ctx.kb_owner = null;
	gfx::_window_focus_callback(win, false);
}

fn void _keyboard_mods_cb(void* data, WlProxy* keyboard, uint serial, uint mods_depressed, uint mods_latched, uint mods_locked, uint group) @local
{
	// Modifiers may arrive without a keymap.
	if (!ctx.xkb_state) return;
	xkb_state_update_mask(ctx.xkb_state, mods_depressed, mods_latched, mods_locked, 0, 0, group);
}

fn void _keyboard_repeat_info_cb(void* data, WlProxy* keyboard, int rate, int delay) @local
{
	ctx.wl_repeat_info_rate = rate;
	ctx.wl_repeat_info_delay = delay;
}


fn void _output_handle_done_cb(void* data, WlProxy* output) @local
{
	GfxMonitorNode* node = data;
	GfxMonitor* mon = &node.mon;

	if (mon.phys_size.x <= 0 || mon.phys_size.y <= 0)
	{
		mon.phys_size = (Vec2)mon.mode.size / 96.0f;
	}

	if (!node.disconnected) return;
	node.disconnected = false;
	gfx::_monitor_callback(gfx::_gfx.root, mon, true);
}

fn void _output_handle_mode_cb(void* data, WlProxy* output, uint flags, int width, int height, int refresh) @local
{
	GfxMonitorNode* node = data;
	GfxMonitor* mon = &node.mon;

	GfxMonitorMode mode;
	mode.size = { width, height };
	mode.refresh_rate = refresh / 1000.0f;
	mode.src = output;

	node.mode_count += 1;
	GfxMonitorMode* modes = malloc(node.mode_count * GfxMonitorMode::size);
	if (node.mode_count > 1)
	{
		modes[:node.mode_count - 1] = node.modes[:node.mode_count - 1];
		free(node.modes);
	}
	modes[node.mode_count - 1] = mode;
	node.modes = modes;

	if (flags & WL_OUTPUT_MODE_CURRENT) mon.mode = mode;
}

fn void _output_set_geometry_cb(void* data, WlProxy* output, int x, int y, int phys_w, int phys_h, int subpixel, ZString make, ZString model, int transform) @local
{
	GfxMonitor* mon = &((GfxMonitorNode*)data).mon;
	mon.origin = { x, y };
	mon.phys_size = { phys_w / 25.4f, phys_h / 25.4f };
}

fn void _output_set_name_cb(void* data, WlProxy* output, ZString name) @local
{
	GfxMonitor* mon = &((GfxMonitorNode*)data).mon;
	sz n = name.len();
	if (n > 127) n = 127;
	mem::copy(&mon.name, name, n);
	mon.name[n] = 0;
}

fn void _output_set_scale_cb(void* data, WlProxy* output, int factor) @local
{
	GfxMonitor* mon = &((GfxMonitorNode*)data).mon;
	mon.scale = (Vec2)factor;
}

fn void _pointer_axis_cb(void* data, WlProxy* pointer, uint time, uint axis, WlFixed value) @local
{
	GfxWindow* win = ctx.mouse_owner;
	if (!win) return;
	Vec2 scroll = {};
	if (!(win.internal.enabled_events.mouse_scroll)) return;
	if (axis == WL_POINTER_AXIS_HORIZONTAL_SCROLL)
	{
		scroll.x = (float)(-value.to_double() / 10.0);
	}
	else if (axis == WL_POINTER_AXIS_VERTICAL_SCROLL)
	{
		scroll.y = (float)(-value.to_double() / 10.0);
	}
	gfx::_mouse_scroll_callback(win, scroll);
}

fn void _pointer_button_cb(void* data, WlProxy* pointer, uint serial, uint time, uint button, uint state) @local
{
	if (state) ctx.input_serial = serial;
	GfxWindow* win = ctx.mouse_owner;
	if (!win) return;
	uint b = button - 0x110;
	switch (b)
	{
		case 1: b = 2;
		case 2: b = 1;
	}
	gfx::_mouse_button_callback(win, (GfxMouseButton)b, !!state);
}

fn void _pointer_enter_cb(void* data, WlProxy* pointer, uint serial, WlProxy* surface, WlFixed surface_x, WlFixed surface_y) @local
{
	if (!surface) return;
	GfxWindow* win = wl_surface_get_user_data(surface);
	ctx.mouse_enter_serial = serial;
	win.internal.mouse_inside = true;
	gfx::_gfx.window_state.mouse_enter = true;
	ctx.mouse_owner = win;
	win.show_mouse(!win.is_mouse_hidden());
	window_set_raw_mouse_mode_platform(win, win.internal.raw_mouse || gfx::_gfx.raw_mouse);
	if (win.internal.capture_mouse && win.internal.in_focus) window_set_capture_mouse_platform(win, true);

	int x = (int)surface_x.to_double();
	int y = (int)surface_y.to_double();
	gfx::_mouse_notify_callback(win, { x, y }, true);
}

fn void _pointer_leave_cb(void* data, WlProxy* pointer, uint serial, WlProxy* surface) @local
{
	if (!surface) return;
	GfxWindow* win = wl_surface_get_user_data(surface);
	if (ctx.mouse_owner == win) ctx.mouse_owner = null;
	foreach (button : GfxMouseButton::values)
	{
		if (!gfx::is_mouse_down(button)) continue;
		gfx::_mouse_button_callback(win, button, false);
		gfx::_gfx.mouse_buttons[button.ordinal].current = false;
	}
	gfx::_mouse_notify_callback(win, win.internal.last_mouse, false);
}

fn void _pointer_motion_cb(void* data, WlProxy* pointer, uint time, WlFixed x, WlFixed y) @local
{
	GfxWindow* win = ctx.mouse_owner;
	if (!win) return;
	int cx = (int)x.to_double();
	int cy = (int)y.to_double();
	gfx::_mouse_motion_callback(win, { cx, cy });
}

fn void _rel_pointer_motion_cb(void* data, WlProxy* rel_pointer, uint time_hi, uint time_lo, WlFixed dx, WlFixed dy, WlFixed dx_unaccel, WlFixed dy_unaccel) @local
{
	GfxWindow* win = ctx.kb_owner;
	if (!win) return;
	gfx::_raw_motion_callback(win, { (float)dx_unaccel.to_double(), (float)dy_unaccel.to_double() });
}

fn void _seat_capabilities_cb(void* data, WlProxy* seat, uint capabilities) @local
{
	if (capabilities & WL_SEAT_CAPABILITY_POINTER && !ctx.wl_pointer)
	{
		ctx.wl_pointer = wl_seat_get_pointer(seat);
		static WlPointerListener listener = {
			.enter = &_pointer_enter_cb,
			.leave = &_pointer_leave_cb,
			.motion = &_pointer_motion_cb,
			.button = &_pointer_button_cb,
			.axis = &_pointer_axis_cb
		};
		wl_pointer_add_listener(ctx.wl_pointer, &listener, data);
	}
	if (capabilities & WL_SEAT_CAPABILITY_KEYBOARD && !ctx.wl_keyboard)
	{
		ctx.wl_keyboard = wl_seat_get_keyboard(seat);
		static WlKeyboardListener listener = {
			.keymap = &_keyboard_keymap_cb,
			.enter = &_keyboard_enter_cb,
			.leave = &_keyboard_leave_cb,
			.key = &_keyboard_key_cb,
			.modifiers = &_keyboard_mods_cb,
			.repeat_info = &_keyboard_repeat_info_cb
		};
		wl_keyboard_add_listener(ctx.wl_keyboard, &listener, data);
	}
	if (!(capabilities & WL_SEAT_CAPABILITY_POINTER) && ctx.wl_pointer)
	{
		if (ctx.mouse_owner) _pointer_leave_cb(data, ctx.wl_pointer, 0, ctx.mouse_owner.src.surface);
		foreach (win : gfx::_gfx.windows)
		{
			if (!win.internal.is_collected) window_set_capture_mouse_platform(win, false);
		}
		wl_pointer_release(ctx.wl_pointer);
		ctx.wl_pointer = null;
		window_set_raw_mouse_mode_platform(null, false);
	}
	if (!(capabilities & WL_SEAT_CAPABILITY_KEYBOARD) && ctx.wl_keyboard)
	{
		if (ctx.kb_owner) _keyboard_leave_cb(data, ctx.wl_keyboard, 0, ctx.kb_owner.src.surface);
		wl_keyboard_release(ctx.wl_keyboard);
		ctx.wl_keyboard = null;
	}
}

fn void _surface_enter_cb(void* data, WlProxy* surface, WlProxy* output) @local
{
	if (!output) return;
	GfxWindow* win = data;
	GfxMonitorNode* node = wl_output_get_user_data(output);
	if (!node) return;
	win.src.active_monitor = node;
}

fn void _xdg_dec_conf_cb(void* data, WlProxy* decoration, uint mode) @local
{
	GfxWindow* win = data;
	if (mode != win.src.decoration_mode) win.src.decoration_mode = mode;
}


fn void _xdg_surface_conf_cb(void* data, WlProxy* xdg_surface, uint serial) @local
{
	xdg_surface_ack_configure(xdg_surface, serial);
	GfxWindow* win = data ?: ctx.kb_owner;
	if (!win) return;
	win.src.configured = true;

	if (win.src.activated != win.src.pending_activated) win.src.activated = win.src.pending_activated;

	if (win.src.maximized != win.src.pending_maximized)
	{
		win.src.maximized = win.src.pending_maximized;
		gfx::_window_check_mode(win);
		if (win.internal.is_collected) return;
	}

	if (win.src.resizing)
	{
		gfx::_window_resized_callback(win, win.size);
		if (win.internal.is_collected) return;
		window_resize_platform(win, win.size);
		if (!(win.internal.flags.transparent)) _window_set_opaque(win);
		gfx::_window_refresh_callback(win, { 0, 0, ...win.size });
	}
}

fn void _xdg_toplevel_close_cb(void* data, WlProxy* toplevel) @local
{
	GfxWindow* win = data;
	if (!win.internal.should_close) gfx::_window_close_callback(win);
}

fn void _xdg_toplevel_conf_cb(void* data, WlProxy* toplevel, int width, int height, WlArray* states) @local
{
	GfxWindow* win = data;
	win.src.pending_activated = false;
	win.src.pending_maximized = false;
	win.src.resizing = false;

	if (states)
	{
		uint* state = states.data;
		sz count = states.size / uint::size;
		for (sz i = 0; i < count; i++)
		{
			switch (state[i])
			{
				case 4: // XDG_TOPLEVEL_STATE_ACTIVATED
					win.src.pending_activated = true;
				case 1: // XDG_TOPLEVEL_STATE_MAXIMIZED
					win.src.pending_maximized = true;
				default:
					break;
			}
		}
	}

	if (width != 0 && height != 0 && (win.width != width || win.height != height))
	{
		win.src.resizing = true;
		win.size = { width, height };
		win.src.size = win.size;
	}
}

fn void _xdg_wm_base_ping_cb(void* data, WlProxy* wm_base, uint serial) @local
{
	xdg_wm_base_pong(wm_base, serial);
}

fn void _xdg_output_logical_pos_cb(void* data, WlProxy* xdg_output, int x, int y) @local
{
	GfxMonitor* mon = &((GfxMonitorNode*)data).mon;
	mon.origin = { x, y };
}

fn void _xdg_output_logical_size_cb(void* data, WlProxy* xdg_output, int width, int height) @local
{
	GfxMonitor* mon = &((GfxMonitorNode*)data).mon;
	float mon_float_width = (float)mon.mode.size.x;
	float scale_x = mon_float_width / (float)width;
	float dpi = scale_x * 96.0f;
	mon.pixel_ratio = dpi >= 192.0f ? 2.0f : 1.0f;
	mon.mode.size = { width, height };
}

fn void _data_device_selection_cb(void* data, WlProxy* device, WlProxy* offer) @local
{
	_wl_data_offer_destroy_with_data(ctx.selection_offer);
	ctx.selection_offer = offer;
	if (!ctx.selection_source || ctx.selection_sync) return;
	if (offer && ((WlDataOfferData*)wl_proxy_get_user_data(offer)).is_own) return;
	wl_data_source_destroy(ctx.selection_source);
	ctx.selection_source = null;
}

<*
 The server has now sent every selection event older than our copy.
*>
fn void _selection_sync_done_cb(void* data, WlProxy* callback, uint callback_data) @local
{
	wl_callback_destroy(callback);
	ctx.selection_sync = null;
}

fn bool _wait_for_configure(GfxWindow* win) @local
{
	while (!win.src.configured)
	{
		// Maybe handle close
		if (wl_display_dispatch(ctx.wl_display) < 0) return false;
		if (win.internal.is_collected || !_has_role(win)) return false;
	}
	return true;
}
// ---



// -- wgpu
struct WgpuSurfaceSourceWaylandSurface
{
	WgpuChainedStruct chain;
	WlDisplay* display;
	WlProxy* surface;
}

// --- Vulkan


alias VkGetPhysicalDeviceWaylandPresentationSupportKHRProc = fn uint(VkPhysicalDevice, uint, WlDisplay*);


struct VkWaylandSurfaceCreateInfoKHR
{
	int sType;
	void* pNext;
	uint flags;
	WlDisplay* display;
	WlProxy* surface;
}
