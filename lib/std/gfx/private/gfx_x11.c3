module std::gfx::x11 @feat(X11_ENABLED) @private;
import std::math, std::collections, std::os, libc, std::time, std::time::clock, std::net;
import std::gfx::egl, std::gfx @public;
import std::gfx::gl @public;

struct X11SelectionTransfer
{
	XWindow requestor;
	Atom property;
	Atom target;
	String text;
	String unsent;
	Clock last_progress;
}

struct X11SelectionPaste
{
	XWindow window;
	bool is_incremental;
	bool is_answered;
	List{char} bytes;
	Clock last_progress;
}

struct X11RawAxis
{
	bool absolute;
	bool has_last;
	double last;
	<* Device units to pixels *>
	double scale;
}

struct GfxX11Ctx
{
	XDisplay* display;
	int context;
	XWindow helper_window;
	String class_name;
	XlibIM im;
	int xrandr_event_base;
	<* 0 without XInput 2 *>
	int xi_opcode;
	int raw_device;
	X11RawAxis[2] raw_axes;
	XWindow x11_source;
	int x11_version;
	int x11_format;
	GfxDataTransferType x11_transfer_type;
	XErrorEvent* x11_error;
	Atom net_current_desktop, net_wm_state_maximized_vert, net_wm_state_maximized_horz, net_wm_bypass_compositor;
	Atom net_wm_state, motif_wm_hints, wm_delete_window, net_wm_sync_request_counter, net_wm_sync_request;
	Atom atom_pair, multiple, targets, save_targets, utf8_string;
	Atom xdnd_type_list, xdnd_selection, xdnd_aware, xdnd_enter, xdnd_position, xdnd_status, xdnd_leave;
	Atom xdnd_drop, xdnd_finished, xdnd_action_copy;
	Atom wm_protocols, wm_state, net_wm_state_fullscreen, net_wm_state_above, net_wm_window_opacity;
	Atom net_wm_name, net_wm_icon, xsel_data, clipboard_atom, clipboard_manager;
	Atom xtext_uri_list, xtext_plain, net_workarea, incr;
	List{X11SelectionTransfer} selection_transfers;
	X11SelectionPaste selection_paste;
	// Second connection plus a private atom, used only to wake a blocked wait.
	XDisplay* request_display;
	Atom gfx_wakeup;
	bool xsync_available;
	bool resize_sync_enabled;
}

GfxX11Ctx ctx;

// --- Gfx

fn void? init_platform(String class_name, GfxInitOption flags)
{
	ctx = { .class_name = class_name };
	ctx.selection_transfers.init(mem);

	xInitThreads();
	ctx.display = xOpenDisplay(null);
	if (!ctx.display) return gfx::X11_DISPLAY_NOT_LOADED~;

	// wake() sends on its own connection so another thread never contends on the
	// main one. Atoms are per-server, so interning on either connection agrees.
	ctx.request_display = xOpenDisplay(null);
	if (!ctx.request_display) return gfx::X11_DISPLAY_NOT_LOADED~;
	ctx.gfx_wakeup = xInternAtom(ctx.display, "_GFX_WAKEUP", 0);

	ctx.net_current_desktop = xInternAtom(ctx.display, "_NET_CURRENT_DESKTOP", 0);
	ctx.net_wm_state_maximized_vert = xInternAtom(ctx.display, "_NET_WM_STATE_MAXIMIZED_VERT", 0);
	ctx.net_wm_state_maximized_horz = xInternAtom(ctx.display, "_NET_WM_STATE_MAXIMIZED_HORZ", 0);
	ctx.net_wm_bypass_compositor = xInternAtom(ctx.display, "_NET_WM_BYPASS_COMPOSITOR", 0);
	ctx.net_wm_state = xInternAtom(ctx.display, "_NET_WM_STATE", 0);
	ctx.motif_wm_hints = xInternAtom(ctx.display, "_MOTIF_WM_HINTS", 0);
	ctx.wm_delete_window = xInternAtom(ctx.display, "WM_DELETE_WINDOW", 0);
	ctx.net_wm_sync_request_counter = xInternAtom(ctx.display, "_NET_WM_SYNC_REQUEST_COUNTER", 0);
	ctx.net_wm_sync_request = xInternAtom(ctx.display, "_NET_WM_SYNC_REQUEST", 0);
	ctx.atom_pair = xInternAtom(ctx.display, "ATOM_PAIR", 0);
	ctx.multiple = xInternAtom(ctx.display, "MULTIPLE", 0);
	ctx.targets = xInternAtom(ctx.display, "TARGETS", 0);
	ctx.save_targets = xInternAtom(ctx.display, "SAVE_TARGETS", 0);
	ctx.utf8_string = xInternAtom(ctx.display, "UTF8_STRING", 0);
	ctx.xdnd_type_list = xInternAtom(ctx.display, "XdndTypeList", 0);
	ctx.xdnd_selection = xInternAtom(ctx.display, "XdndSelection", 0);
	ctx.xdnd_aware = xInternAtom(ctx.display, "XdndAware", 0);
	ctx.xdnd_enter = xInternAtom(ctx.display, "XdndEnter", 0);
	ctx.xdnd_position = xInternAtom(ctx.display, "XdndPosition", 0);
	ctx.xdnd_status = xInternAtom(ctx.display, "XdndStatus", 0);
	ctx.xdnd_leave = xInternAtom(ctx.display, "XdndLeave", 0);
	ctx.xdnd_drop = xInternAtom(ctx.display, "XdndDrop", 0);
	ctx.xdnd_finished = xInternAtom(ctx.display, "XdndFinished", 0);
	ctx.xdnd_action_copy = xInternAtom(ctx.display, "XdndActionCopy", 0);
	ctx.wm_protocols = xInternAtom(ctx.display, "WM_PROTOCOLS", 0);
	ctx.wm_state = xInternAtom(ctx.display, "WM_STATE", 0);
	ctx.net_wm_state_fullscreen = xInternAtom(ctx.display, "_NET_WM_STATE_FULLSCREEN", 0);
	ctx.net_wm_state_above = xInternAtom(ctx.display, "_NET_WM_STATE_ABOVE", 0);
	ctx.net_wm_window_opacity = xInternAtom(ctx.display, "_NET_WM_WINDOW_OPACITY", 0);
	ctx.net_wm_name = xInternAtom(ctx.display, "_NET_WM_NAME", 0);
	ctx.net_wm_icon = xInternAtom(ctx.display, "_NET_WM_ICON", 0);
	ctx.incr = xInternAtom(ctx.display, "INCR", 0);
	ctx.xsel_data = xInternAtom(ctx.display, "XSEL_DATA", 0);
	ctx.clipboard_atom = xInternAtom(ctx.display, "CLIPBOARD", 0);
	ctx.clipboard_manager = xInternAtom(ctx.display, "CLIPBOARD_MANAGER", 0);
	ctx.net_workarea = xInternAtom(ctx.display, "_NET_WORKAREA", 0);
	ctx.xtext_uri_list = xInternAtom(ctx.display, "text/uri-list", 0);
	ctx.xtext_plain = xInternAtom(ctx.display, "text/plain", 0);

	ctx.context = xUniqueContext();
	if (!ctx.context) return gfx::X11_CTX_CREATION_FAILED~;

	ctx.helper_window = _create_property_window();
	if (!ctx.helper_window) return gfx::X11_WINDOW_CREATION_FAILED~;

	dload_cursor_xi_ext();
	if (xi_query_version_fn)
	{
		// From 2.1, raw motion also arrives while a mouse button is held.
		int major = 2;
		int minor = 2;
		int opcode, event_base, error;
		if (xQueryExtension(ctx.display, "XInputExtension", &opcode, &event_base, &error)
			&& xi_query_version_fn(ctx.display, &major, &minor) == 0)
		{
			ctx.xi_opcode = opcode;
		}
	}

	Pixmap blank = xCreateBitmapFromData(ctx.display, xDefaultRootWindow(ctx.display), &&(char[1]){}, 1, 1);
	if (blank)
	{
		XColor dummy;
		gfx::_gfx.hidden_mouse = (GfxMouse*)xCreatePixmapCursor(ctx.display, blank, blank, &dummy, &dummy, 0, 0);
		xFreePixmap(ctx.display, blank);
	}
	gfx::_gfx.unix_clipboard = null;

	xSetErrorHandler(&_error_handler);
	xSync(ctx.display, 0);

	xSetLocaleModifiers("");
	xRegisterIMInstantiateCallback(ctx.display, null, null, null, (void*)&_x11_im_init_callback, null);

	int error_base;
	if (xRRQueryExtension(ctx.display, &ctx.xrandr_event_base, &error_base) != 0)
	{
		xRRSelectInput(ctx.display, xRootWindow(ctx.display, xDefaultScreen(ctx.display)), 1 << 2); // RROutputChangeNotifyMask
	}

	ctx.resize_sync_enabled = flags.enable_x11_resize_sync;
	if (ctx.resize_sync_enabled) _init_xsync();
}

fn void destroy_platform()
{
	if (ctx.display)
	{
		if (xGetSelectionOwner(ctx.display, ctx.clipboard_atom) == ctx.helper_window)
		{
			xConvertSelection(ctx.display, ctx.clipboard_manager, ctx.save_targets, 0, ctx.helper_window, 0);
			while (_handle_clipboard_selection_helper() != 0) {}
		}
		xUnregisterIMInstantiateCallback(ctx.display, null, null, null, (void*)&_x11_im_init_callback, null);
	}
	while (ctx.selection_transfers.len()) _end_transfer(ctx.selection_transfers.len() - 1);
	ctx.selection_transfers.free();
	_end_paste(&ctx.selection_paste);
	if (ctx.im) xCloseIM(ctx.im);
	if (gfx::_gfx.unix_clipboard) free(gfx::_gfx.unix_clipboard);
	if (gfx::_gfx.hidden_mouse) free_mouse(gfx::_gfx.hidden_mouse);
	if (ctx.helper_window) xDestroyWindow(ctx.display, ctx.helper_window);
	if (ctx.request_display) xCloseDisplay(ctx.request_display);
	if (ctx.display) xCloseDisplay(ctx.display);

	dlclose_cursor_xi_ext();
	ctx = {};
}

fn void poll_events_platform()
{
	gfx::_reset_prev_state();
	xPending(ctx.display);
	while (xQLength(ctx.display)) _handle_event();
	_expire_selections();
}

<*
 Interrupt a blocked _wait_platform.

 A client message addressed to our own helper window lands in the same event queue
 the wait already watches, so no second descriptor is needed. An event mask of 0
 delivers to the client that created the window regardless of event selection, and
 _handle_event drops it because the helper window is not registered in the window
 context.
*>
fn void wake()
{
	if (!ctx.request_display || !ctx.helper_window) return;
	XEvent ev;
	ev.xclient.type = 33; // ClientMessage
	ev.xclient.send_event = 1;
	ev.xclient.display = ctx.request_display;
	ev.xclient.window = ctx.helper_window;
	ev.xclient.message_type = ctx.gfx_wakeup;
	ev.xclient.format = 8;
	xSendEvent(ctx.request_display, ctx.helper_window, 0, 0, &ev);
	xFlush(ctx.request_display);
}

fn void _wait_platform(Duration duration)
{
	// A wake is an ordinary client message on this connection, so one descriptor
	// covers both real events and wakes, and a wake posted before we get here is
	// already queued and therefore seen by xPending below.
	Posix_pollfd fd = { .fd = xConnectionNumber(ctx.display), .events = os::POLLIN };

	defer poll_events_platform();

	bool infinity = duration == gfx::WAIT_FOREVER;
	Clock start = clock::now();
	while (!xPending(ctx.display))
	{
		long ms = -1;
		if (!infinity)
		{
			Duration diff = duration - start.to_now().to_duration();
			if (diff <= time::DURATION_ZERO) break;
			ms = min(diff.to_ms(), CInt::max);
			if (ms < 1) ms = 1;
		}
		if (ctx.selection_paste.window) ms = gfx::_limit_wait(ms, ctx.selection_paste.last_progress);
		foreach (&transfer : ctx.selection_transfers) ms = gfx::_limit_wait(ms, transfer.last_progress);
		if (ms == 0) break;
		int ready = os::poll(&fd, 1, (CInt)ms);
		if (ready < 0)
		{
			switch (libc::errno())
			{
				case EINTR:
				case EAGAIN:
					continue;
				default:
					return;
			}
		}
		if (!ready) continue;
		if (!(fd.revents & os::POLLIN)) break;
	}
}


// --- GfxMonitor functions

fn GfxGammaRamp? monitor_get_gamma_ramp(GfxMonitor* monitor, Allocator a)
{
	sz size = (sz)xRRGetCrtcGammaSize(ctx.display, monitor.node.crtc);
	if (!size) return gfx::CANNOT_RETRIEVE_GAMMA~;
	XRRCrtcGamma* gamma = xRRGetCrtcGamma(ctx.display, monitor.node.crtc);
	if (!gamma) return gfx::CANNOT_RETRIEVE_GAMMA~;
	defer xRRFreeGamma(gamma);
	ushort[] rgb = alloc::alloc_array(a, ushort, size * 3);
	ushort[] red = rgb[:size];
	ushort[] green = rgb[size:size];
	ushort[] blue = rgb[size * 2:size];
	red[:size] = gamma.red[:size];
	green[:size] = gamma.green[:size];
	blue[:size] = gamma.blue[:size];
	return { red, green, blue, a };
}

fn GfxMonitorMode[] monitor_get_modes(GfxMonitor* monitor)
{
	if (!monitor || !monitor.node) return {};
	XRRScreenResources* res = xRRGetScreenResourcesCurrent(ctx.display, xDefaultRootWindow(ctx.display));
	if (!res) return {};
	defer xRRFreeScreenResources(res);

	XRRCrtcInfo* ci = xRRGetCrtcInfo(ctx.display, res, monitor.node.crtc);
	if (!ci) return {};
	defer xRRFreeCrtcInfo(ci);

	GfxXRROutputInfo* oi = xRRGetOutputInfo(ctx.display, res, monitor.node.rr_output);
	if (!oi) return {};
	defer xRRFreeOutputInfo(oi);

	List{GfxMonitorMode} modes;
	for (int i = 0; i < oi.nmode; i++)
	{
		GfxMonitorMode mode;
		if (_get_mode(ci, res, oi.modes[i], &mode) != null)
		{
			modes.push(mode);
		}
	}
	return modes.array_view();
}

fn GfxRect monitor_get_workarea(GfxMonitor* monitor)
{
	XWindow root = xDefaultRootWindow(ctx.display);
	GfxRect mon_rect = { ...monitor.origin, ...monitor.mode.size };

	if (ctx.net_workarea == 0) return mon_rect;

	Atom actual_type;
	int actual_format;
	CULong items_read, items_left;
	CLong* propdata = null;

	int status = xGetWindowProperty(ctx.display, root, ctx.net_workarea, 0L, 4L, 0, 6 /* XA_CARDINAL */,
		&actual_type, &actual_format, &items_read, &items_left, (char**)&propdata);

	if (status == 0 && items_read >= 4 && propdata != null)
	{
		defer xFree(propdata);
		int ux = (int)propdata[0];
		int uy = (int)propdata[1];
		int uw = (int)propdata[2];
		int uh = (int)propdata[3];

		int x1 = math::max(mon_rect.x, ux);
		int y1 = math::max(mon_rect.y, uy);
		int x2 = math::min(mon_rect.x + mon_rect.width, ux + uw);
		int y2 = math::min(mon_rect.y + mon_rect.height, uy + uh);

		if (x2 > x1 && y2 > y1) return { x1, y1, x2 - x1, y2 - y1 };
	}

	return mon_rect;
}

fn void monitor_node_free(GfxMonitorNode* node) {}

fn void? monitor_request_mode(GfxMonitor* mon, GfxMonitorMode* mode, GfxMonitorModeRequest request)
{
	if (!mon || !mon.node) return gfx::MONITOR_MODE_CHANGE_FAILED~;
	XRRScreenResources* res = xRRGetScreenResourcesCurrent(ctx.display, xDefaultRootWindow(ctx.display));
	if (!res) return gfx::MONITOR_MODE_CHANGE_FAILED~;
	defer xRRFreeScreenResources(res);

	XRRCrtcInfo* ci = xRRGetCrtcInfo(ctx.display, res, mon.node.crtc);
	if (!ci) return gfx::MONITOR_MODE_CHANGE_FAILED~;
	defer xRRFreeCrtcInfo(ci);

	GfxXRROutputInfo* oi = xRRGetOutputInfo(ctx.display, res, mon.node.rr_output);
	if (!oi) return gfx::MONITOR_MODE_CHANGE_FAILED~;
	defer xRRFreeOutputInfo(oi);

	for (int i = 0; i < oi.nmode; i++)
	{
		GfxMonitorMode found_mode;
		void* mi = _get_mode(ci, res, oi.modes[i], &found_mode);
		if (mi == null) continue;
		if (mode.equals_request(&found_mode, request)) return monitor_set_mode(mon, &found_mode);
	}
	return gfx::MONITOR_MODE_CHANGE_FAILED~;
}

fn void? monitor_set_gamma(GfxMonitor* monitor, float gamma)
{
	sz size = (sz)xRRGetCrtcGammaSize(ctx.display, monitor.node.crtc);
	if (!size) return gfx::GAMMA_COULD_NOT_BE_SET~;

	XRRCrtcGamma* gamma_data = xRRAllocGamma((int)size);
	defer xRRFreeGamma(gamma_data);
	for (sz i = 0; i < size; i++)
	{
		ushort g = (ushort)gfx::_gamma_for_index(gamma, i, size);
		gamma_data.red[i] = g;
		gamma_data.green[i] = g;
		gamma_data.blue[i] = g;
	}
	xRRSetCrtcGamma(ctx.display, monitor.node.crtc, gamma_data);
}

fn void? monitor_set_gamma_ramp(GfxMonitor* monitor, GfxGammaRamp ramp)
{
	sz size = (sz)xRRGetCrtcGammaSize(ctx.display, monitor.node.crtc);
	if (size != ramp.red.len) return gfx::GAMMA_COULD_NOT_BE_SET~;

	XRRCrtcGamma* gamma = xRRAllocGamma((int)size);
	if (!gamma) return gfx::GAMMA_COULD_NOT_BE_SET~;
	defer xRRFreeGamma(gamma);

	gamma.red[:size] = ramp.red[..];
	gamma.green[:size] = ramp.green[..];
	gamma.blue[:size] = ramp.blue[..];
	xRRSetCrtcGamma(ctx.display, monitor.node.crtc, gamma);
}

fn void? monitor_set_mode(GfxMonitor* mon, GfxMonitorMode* mode)
{
	bool out = false;
	XRRScreenResources* res = xRRGetScreenResourcesCurrent(ctx.display, xDefaultRootWindow(ctx.display));
	XRRCrtcInfo* ci = xRRGetCrtcInfo(ctx.display, res, mon.node.crtc);
	if (xRRSetCrtcConfig(ctx.display, res, mon.node.crtc, 0, ci.x, ci.y, (RRMode)(uptr)mode.src, ci.rotation, ci.outputs, ci.noutput) == 0) out = true;
	xRRFreeCrtcInfo(ci);
	xRRFreeScreenResources(res);
	if (!out) return gfx::MONITOR_MODE_CHANGE_FAILED~;
	mon.mode = *mode;
}

fn void poll_monitors()
{
	XWindow root = xDefaultRootWindow(ctx.display);
	XRRScreenResources* res = xRRGetScreenResourcesCurrent(ctx.display, root);
	if (res == null) return;
	RROutput primary = xRRGetOutputPrimary(ctx.display, root);

	for (GfxMonitorNode* node = gfx::_gfx.monitors.list.head; node != null; node = node.next) node.disconnected = true;

	for (int i = 0; i < res.noutput; i++)
	{
		GfxMonitorNode* node = null;
		for (node = gfx::_gfx.monitors.list.head; node != null; node = node.next)
		{
			if (node.rr_output == res.outputs[i]) break;
		}
		GfxXRROutputInfo* info = xRRGetOutputInfo(ctx.display, res, res.outputs[i]);
		if (!info) continue;
		defer xRRFreeOutputInfo(info);
		if (node)
		{
			node.disconnected = info.connection == 1 /* RR_Disconnected */;
			if (!node.disconnected && node.rr_output == primary) gfx::_gfx.monitors.primary = node;
			continue;
		}

		GfxMonitor monitor;
		if (info.connection != 0 || info.crtc == 0) continue;

		XRRCrtcInfo* ci = xRRGetCrtcInfo(ctx.display, res, info.crtc);
		if (ci == null) continue;
		defer xRRFreeCrtcInfo(ci);

		float phys_w = (float)info.mm_width / 25.4f;
		float phys_h = (float)info.mm_height / 25.4f;

		sz n = info.name.len();
		if (n > 127) n = 127;
		mem::copy(&monitor.name, info.name, n);
		monitor.name[n] = 0;

		if (phys_w > 0.0f && phys_h > 0.0f)
		{
			monitor.phys_size = { phys_w, phys_h };
		}
		else
		{
			monitor.phys_size = { ci.width / 96.0f, ci.height / 96.0f };
		}

		monitor.origin = { ci.x, ci.y };

		float dpi = 96.0f;
		_get_system_content_dpi(&dpi);
		monitor.scale = (Vec2)(dpi / 96.0f);
		monitor.pixel_ratio = dpi >= 192.0f ? 2.0f : 1.0f;

		void* mi = _get_mode(ci, res, ci.mode, &monitor.mode);
		if (mi == null) continue;

		node = gfx::_monitor_add(&monitor);
		node.rr_output = res.outputs[i];
		node.crtc = info.crtc;
		if (node.rr_output == primary) gfx::_gfx.monitors.primary = node;
		gfx::_monitor_callback(gfx::_gfx.root, &node.mon, true);
	}

	xRRFreeScreenResources(res);
	gfx::refresh_monitors();
}

// --- GfxMouse and mouse related

fn GfxMouse*? create_mouse(char* data, GfxSize size, GfxFormat format)
{
	if (!xcursor_image_create_fn) return gfx::IMAGE_COULD_NOT_LOAD~;
	XcursorImage* native = xcursor_image_create_fn(...size);
	if (!native) return gfx::IMAGE_COULD_NOT_LOAD~;
	defer xcursor_image_destroy_fn(native);
	sz bytesize = (sz)size.x * size.y * 4;
	native.xhot = 0;
	native.yhot = 0;
	mem::clear(native.pixels, bytesize);
	mem::copy(native.pixels, data, bytesize);
	XCursor cursor = xcursor_image_load_cursor_fn(ctx.display, native);
	if (!cursor) return gfx::MOUSE_NOT_SUPPORTED~;
	return (GfxMouse*)cursor;
}

fn GfxMouse*? create_standard_mouse(GfxMouseIcon mouse)
{
	uint mouse_icon = 0;
	switch (mouse)
	{
		case NORMAL: mouse_icon = 68; // XC_left_ptr
		case ARROW: mouse_icon = 68;
		case IBEAM: mouse_icon = 152; // XC_xterm
		case WAIT: mouse_icon = 150; // XC_watch
		case CROSSHAIR: mouse_icon = 130; // XC_tcross
		case PROGRESS: mouse_icon = 150;
		case RESIZE_NWSE: mouse_icon = 134;
		case RESIZE_NESW: mouse_icon = 136;
		case RESIZE_EW: mouse_icon = 108;
		case RESIZE_NS: mouse_icon = 116;
		case RESIZE_NW: mouse_icon = 134;
		case RESIZE_N: mouse_icon = 138;
		case RESIZE_NE: mouse_icon = 136;
		case RESIZE_E: mouse_icon = 96;
		case RESIZE_SE: mouse_icon = 14;
		case RESIZE_S: mouse_icon = 16;
		case RESIZE_SW: mouse_icon = 12;
		case RESIZE_W: mouse_icon = 70;
		case RESIZE_ALL: mouse_icon = 52; // XC_fleur
		case NOT_ALLOWED: mouse_icon = 88; // XC_pirate
		case POINTING_HAND: mouse_icon = 60; // XC_hand2
		default: return gfx::MOUSE_NOT_SUPPORTED~;
	}
	XCursor cursor = xCreateFontCursor(ctx.display, mouse_icon);
	if (!cursor) return gfx::MOUSE_NOT_SUPPORTED~;
	return (GfxMouse*)cursor;
}

fn void free_mouse(GfxMouse* mouse)
{
	xFreeCursor(ctx.display, (XCursor)mouse);
}

fn GfxPoint get_global_mouse()
{
	int x, y, f_x, f_y;
	uint z;
	XWindow window1, window2;
	xQueryPointer(ctx.display, xDefaultRootWindow(ctx.display), &window1, &window2, &f_x, &f_y, &x, &y, &z);
	return { f_x, f_y };
}

// --- GfxWindow

fn void window_blit_surface(GfxWindow* win, GfxSurface* surface)
{
	GfxPoint min = math::min(win.size, surface.size);
	gfx::copy_image_data(surface.native.buffer, surface.size.x, min.y, surface.native.format, surface.data, surface.format, surface.convert_fn);
	xPutImage(ctx.display, win.src.window, win.src.gc, surface.native.bitmap, 0, 0, 0, 0, (uint)min.x, (uint)min.y);
	_handle_present(win);
}

fn void? window_create_platform(GfxWindow* win, String name, GfxWindowFlags flags)
{
	win.src.backing = {};
	if (flags.open_gl || flags.egl)
	{
		win.src.window = 0;
		if (flags.open_gl) win.create_opengl_context(gfx::get_global_opengl_hints())!;
		if (flags.egl) egl::create_context(win, gfx::get_global_opengl_hints())!;
	}
	else
	{
		XVisualInfo visual;
		_get_visual_for_window(&visual, win.internal.flags.transparent);
		_create_window(visual, name, flags, win)!;
	}
	// Maximized and floating are installed as initial EWMH properties by
	// _create_window.  Client messages are only valid once the window is mapped.
	GfxWindowFlags runtime_flags = flags;
	runtime_flags.maximize = false;
	runtime_flags.floating = false;
	gfx::_window_set_flags(win, runtime_flags, {});
	win.internal.flags = flags;
}

fn void window_destroy_platform(GfxWindow* win)
{
	_term_resize_sync(win);
	if (win.src.ic)
	{
		xDestroyIC(win.src.ic);
		win.src.ic = null;
	}
	xFreeGC(ctx.display, win.src.gc);
	xDeleteContext(ctx.display, win.src.window, ctx.context);
	xDestroyWindow(ctx.display, win.src.window);
}

fn GfxPoint window_fetch_size(GfxWindow* win)
{
	XWindowAttributes attribs;
	xGetWindowAttributes(ctx.display, win.src.window, &attribs);
	win.size = { attribs.width, attribs.height };
	return win.get_size();
}

fn GfxRect _window_bounds_from_server(GfxWindow* win) @local
{
	XWindowAttributes attrs;
	if (!xGetWindowAttributes(ctx.display, win.src.window, &attrs)) return win.bounds;
	GfxPoint origin = { attrs.x, attrs.y };
	XWindow root = xDefaultRootWindow(ctx.display);
	if (win.src.parent != root)
	{
		XWindow dummy;
		xTranslateCoordinates(ctx.display, win.src.parent, root, ...origin, &origin.x, &origin.y, &dummy);
	}
	return { ...origin, attrs.width, attrs.height };
}

fn GfxMonitor*? window_find_monitor(GfxWindow* win)
{
	XWindowAttributes attrs;
	if (xGetWindowAttributes(ctx.display, win.src.window, &attrs) == 0) return NOT_FOUND~;
	for (GfxMonitorNode* node = gfx::_gfx.monitors.list.head; node != null; node = node.next)
	{
		if ((attrs.x < node.mon.origin.x + node.mon.mode.size.x) && (attrs.x + attrs.width > node.mon.origin.x) &&
		(attrs.y < node.mon.origin.y + node.mon.mode.size.y) && (attrs.y + attrs.height > node.mon.origin.y))
		{
			return &node.mon;
		}
	}
	return gfx::_gfx.monitors.list.head ? &gfx::_gfx.monitors.list.head.mon : NOT_FOUND~;
}

fn void window_flash(GfxWindow* win, GfxFlashRequest request)
{
	if (win.has_focus() && request != CANCEL) return;
	XWMHints* wmhints = xGetWMHints(ctx.display, win.src.window);
	if (!wmhints) return;
	if (request)
	{
		wmhints.flags |= 1 << 8; // XUrgencyHint
		if (request == BRIEFLY) win.src.flash_end = clock::now() + time::sec(1).to_nano();
		if (request == UNTIL_FOCUSED) win.src.flash_end = clock::FAR_FUTURE;
	}
	else
	{
		win.src.flash_end = {};
		wmhints.flags &= ~(1 << 8);
	}
	xSetWMHints(ctx.display, win.src.window, wmhints);
	xFree(wmhints);
}

fn void window_focus(GfxWindow* win)
{
	XWindowAttributes attr;
	xGetWindowAttributes(ctx.display, win.src.window, &attr);
	if (attr.map_state != 2 /* IsViewable */) return;
	xSetInputFocus(ctx.display, win.src.window, 1 /* RevertToPointerRoot */, 0);
	xFlush(ctx.display);
}

fn void window_hide(GfxWindow* win)
{
	win.internal.flags.hide = true;
	xUnmapWindow(ctx.display, win.src.window);
	xFlush(ctx.display);
}

fn bool window_is_floating(GfxWindow* win)
{
	Atom actual_type;
	int actual_format;
	CULong nitems, bytes_after;
	Atom* prop_return = null;
	int status = xGetWindowProperty(ctx.display, win.src.window, ctx.net_wm_state, 0, ~0, 0, 4, &actual_type, &actual_format, &nitems, &bytes_after, (char**)&prop_return);
	if (status != 0 || actual_type != 4) return false;
	for (CULong i = 0; i < nitems; i++) if (prop_return[i] == ctx.net_wm_state_above) return true;
	if (prop_return != null) xFree(prop_return);
	return false;
}

fn bool window_is_hidden(GfxWindow* win)
{
	XWindowAttributes window_attributes;
	xGetWindowAttributes(ctx.display, win.src.window, &window_attributes);
	return window_attributes.map_state != 2;
}

fn bool window_is_maximized(GfxWindow* win)
{
	Atom actual_type;
	int actual_format;
	CULong nitems, bytes_after;
	Atom* prop_data = null;
	int status = xGetWindowProperty(ctx.display, win.src.window, ctx.net_wm_state, 0, 1024, 0, 4, &actual_type, &actual_format, &nitems, &bytes_after, (char**)&prop_data);
	if (status != 0) { if (prop_data != null) xFree(prop_data); return false; }
	for (CULong i = 0; i < nitems; i++)
	{
		if (prop_data[i] == ctx.net_wm_state_maximized_vert || prop_data[i] == ctx.net_wm_state_maximized_horz)
		{
			xFree(prop_data);
			return true;
		}
	}
	if (prop_data != null) xFree(prop_data);
	return false;
}

fn bool window_is_minimized(GfxWindow* win)
{
	Atom actual_type;
	int actual_format;
	CULong nitems, bytes_after;
	CLong* prop_data = null;
	int status = xGetWindowProperty(ctx.display, win.src.window, ctx.wm_state, 0, 2, 0, ctx.wm_state, &actual_type, &actual_format, &nitems, &bytes_after, (char**)&prop_data);
	bool minimized = status == 0 && actual_type == ctx.wm_state && actual_format == 32 && nitems >= 1 && prop_data[0] == 3 /* IconicState */;
	if (prop_data != null) xFree(prop_data);
	return minimized;
}

fn void window_maximize_platform(GfxWindow* win) => _toggle_maximized(win, true);

fn void window_minimize_platform(GfxWindow* win)
{
	if (x11::window_is_maximized(win)) return;
	win.internal.old_bounds = win.bounds;
	xIconifyWindow(ctx.display, win.src.window, xDefaultScreen(ctx.display));
	xFlush(ctx.display);
}

fn void window_move_mouse(GfxWindow* win, GfxPoint where)
{
	int root_x, root_y, win_x, win_y;
	uint mask;
	XWindow root_ret, child_ret;
	xQueryPointer(ctx.display, xDefaultRootWindow(ctx.display), &root_ret, &child_ret, &root_x, &root_y, &win_x, &win_y, &mask);
	win.internal.last_mouse = where - win.origin;
	if (win_x == where.x && win_y == where.y) return;
	xWarpPointer(ctx.display, 0, win.src.window, 0, 0, 0, 0, ...(where - win.origin));
}

fn void window_move_platform(GfxWindow* win, GfxPoint where)
{
	win.origin = where;
	xMoveWindow(ctx.display, win.src.window, ...where);
}

fn void window_raise(GfxWindow* win)
{
	xMapRaised(ctx.display, win.src.window);
	window_set_fullscreen(win, win.is_fullscreen());
}

fn void window_resize_platform(GfxWindow* win, GfxSize size)
{
	win.size = size;
	xResizeWindow(ctx.display, win.src.window, (uint)size.x, (uint)size.y);
	if (win.internal.flags.no_resize)
	{
		XSizeHints sh;
		sh.flags = (1 << 4) | (1 << 5);
		sh.min_width = sh.max_width = size.x;
		sh.min_height = sh.max_height = size.y;
		xSetWMSizeHints(ctx.display, win.src.window, &sh, 0);
	}
}

fn void window_restore_platform(GfxWindow* win)
{
	_toggle_maximized(win, false);
	xFlush(ctx.display);
}

fn void window_set_aspect_ratio(GfxWindow* win, int w, int h)
{
	if (w == 0 && h == 0) return;
	XSizeHints hints;
	CLong flags;
	xGetWMNormalHints(ctx.display, win.src.window, &hints, &flags);
	hints.flags |= (1 << 6); // PAspect
	hints.min_aspect.x = w; hints.max_aspect.x = w;
	hints.min_aspect.y = h; hints.max_aspect.y = h;
	xSetWMNormalHints(ctx.display, win.src.window, &hints);
}

fn void window_set_border(GfxWindow* win, bool border)
{
	win.internal.flags.no_border = !border;
	X11WindowHints hints;
	hints.flags = 2;
	hints.decorations = border ? 1 : 0;
	xChangeProperty(ctx.display, win.src.window, ctx.motif_wm_hints, ctx.motif_wm_hints, 32, 0, (char*)&hints, X11WindowHints::members.len);
}

fn void window_set_capture_mouse_platform(GfxWindow* win, bool state)
{
	if (state)
	{
		uint event_mask = (1 << 2) | (1 << 3) | (1 << 6); // Button press/release + pointer motion
		// With owner_events on, each raw motion would arrive twice.
		xGrabPointer(ctx.display, win.src.window, 0, event_mask, 1, 1, win.src.window, 0, 0);
	}
	else
	{
		xUngrabPointer(ctx.display, 0);
	}
}

fn void window_set_floating(GfxWindow* win, bool floating) => _window_set_atom(win, ctx.net_wm_state_above, floating);

fn void window_set_fullscreen(GfxWindow* win, bool fullscreen)
{
	if (fullscreen)
	{
		win.internal.flags.fullscreen = true;
		win.internal.old_bounds = win.bounds;
	}
	else
	{
		win.internal.flags.fullscreen = false;
	}

	xRaiseWindow(ctx.display, win.src.window);
	_window_set_atom(win, ctx.net_wm_state_fullscreen, fullscreen);

	if (!(win.internal.flags.transparent))
	{
		char value = (char)fullscreen;
		xChangeProperty(ctx.display, win.src.window, ctx.net_wm_bypass_compositor, 6 /* XA_CARDINAL */, 32, 0, &value, 1);
	}
}

fn bool window_set_icon(GfxWindow* win, char* data_src, int w, int h, GfxFormat format, GfxWindowIconType type)
{
	if (data_src == null)
	{
		return !!xChangeProperty(ctx.display, win.src.window, ctx.net_wm_icon, 6, 32, 0, null, 0);
	}
	int count = 2 + (w * h);
	CULong* data = calloc((sz)count * CULong::size);
	data[0] = (CULong)w;
	data[1] = (CULong)h;

	gfx::copy_image_data_64((char*)&data[2], w, h, BGRA8, data_src, format, true, null);
	bool res = true;
	if (type & TASKBAR)
	{
		res = !!xChangeProperty(ctx.display, win.src.window, ctx.net_wm_icon, 6, 32, 0, (char*)data, count);
	}

	gfx::copy_image_data_64((char*)&data[2], w, h, BGRA8, data_src, format, false, null);

	if (type & WINDOW)
	{
		XWMHints wm_hints;
		wm_hints.flags = 1 << 2; // IconPixmapHint

		int depth = xDefaultDepth(ctx.display, xDefaultScreen(ctx.display));
		void* image = xCreateImage(ctx.display, xDefaultVisual(ctx.display, xDefaultScreen(ctx.display)),
		(uint)depth, 2 /* ZPixmap */, 0, (char*)&data[2], (uint)w, (uint)h, 32, 0);

		wm_hints.icon_pixmap = xCreatePixmap(ctx.display, win.src.window, (uint)w, (uint)h, (uint)depth);
		xPutImage(ctx.display, wm_hints.icon_pixmap, xDefaultGC(ctx.display, xDefaultScreen(ctx.display)), image, 0, 0, 0, 0, (uint)w, (uint)h);
		((XImageHeader*)image).data = null;
		xDestroyImage(image);

		xSetWMHints(ctx.display, win.src.window, &wm_hints);
	}

	free(data);
	xFlush(ctx.display);
	return res;
}

fn void window_set_max_size(GfxWindow* win, GfxSize size)
{
	CLong flags;
	XSizeHints hints;
	xGetWMNormalHints(ctx.display, win.src.window, &hints, &flags);
	hints.flags |= 1 << 5; // PMaxSize
	hints.max_width = size.x; hints.max_height = size.y;
	xSetWMNormalHints(ctx.display, win.src.window, &hints);
}

fn void window_set_min_size(GfxWindow* win, GfxSize size)
{
	CLong flags;
	XSizeHints hints;
	xGetWMNormalHints(ctx.display, win.src.window, &hints, &flags);
	hints.flags |= 1 << 4; // PMinSize
	hints.min_width = size.x; hints.min_height = size.y;
	xSetWMNormalHints(ctx.display, win.src.window, &hints);
}

fn void window_set_mouse_passthrough(GfxWindow* win, bool passthrough)
{
	if (passthrough)
	{
		Region region = xCreateRegion();
		if (xshape_combine_region_fn) xshape_combine_region_fn(ctx.display, win.src.window, 2, 0, 0, region, 0);
		xDestroyRegion(region);
		return;
	}
	if (xshape_combine_mask_fn) xshape_combine_mask_fn(ctx.display, win.src.window, 2, 0, 0, 0, 0);
}

fn void window_set_mouse_platform(GfxWindow* win, GfxMouse* mouse)
{
	xDefineCursor(ctx.display, win.src.window, (XCursor)mouse);
}

fn void window_set_name(GfxWindow* win, String name) => @pool()
{
	ZString cstring = name.zstr_copy(tmem);
	xutf8SetWMProperties(ctx.display, win.src.window, cstring, cstring, null, 0, null, null, null);
	xStoreName(ctx.display, win.src.window, cstring);
	xChangeProperty(ctx.display, win.src.window, ctx.net_wm_name, ctx.utf8_string, 8, 0, cstring, name.len);
}

fn void window_set_opacity(GfxWindow* win, float opacity)
{
	uint value = (uint)math::round(uint::max * opacity);
	xChangeProperty(ctx.display, win.src.window, ctx.net_wm_window_opacity, 6, 32, 0, (char*)&value, 1);
}

fn void window_set_raw_mouse_mode_platform(GfxWindow* win, bool state)
{
	if (!ctx.xi_opcode) return;
	// The selection is shared by all windows.
	bool enabled = state || gfx::_gfx.raw_mouse;
	foreach (other : gfx::_gfx.windows)
	{
		if (!other.internal.is_collected && other.internal.raw_mouse) enabled = true;
	}
	ctx.raw_device = 0;
	char[4] mask;
	if (enabled) xi_set_mask(&mask, 17 /* XI_RawMotion */);
	XIEventMask em;
	em.deviceid = 1; // XIAllMasterDevices
	em.mask_len = 4;
	em.mask = (char*)&mask;
	xi_select_events_fn(ctx.display, xDefaultRootWindow(ctx.display), &em, 1);
}

fn void window_show_platform(GfxWindow* win)
{
	win.internal.flags.hide = false;
	if (!window_is_hidden(win)) return;
	xMapWindow(ctx.display, win.src.window);
	_wait_for_show_event(win);
	window_move_platform(win, win.origin);
	window_set_fullscreen(win, win.is_fullscreen());
}

// Window - opengl

fn void? window_init_opengl_context_platform(GfxWindow* win, GfxGlContext* context, GfxGlHints* hints) => @pool()
{
	// Does nothing if init() already loaded OpenGL.
	load_opengl()!;
	win.src.ctx.native = context;
	win.src.backing = { .opengl };

	bool show_window = false;
	String name = "";
	if (win.src.window)
	{
		show_window = !window_is_minimized(win);
		name = _window_name(win.src.window);
		x11::window_destroy_platform(win);
	}

	bool transparent = win.internal.flags.transparent;

	FixedList{int, 40} stack;
	stack.push_all({
		GLX_X_VISUAL_TYPE, GLX_TRUE_COLOR,
		GLX_X_RENDERABLE, 1,
		GLX_RENDER_TYPE, GLX_RGBA_BIT,
		GLX_DRAWABLE_TYPE, GLX_WINDOW_BIT,
		GLX_DOUBLEBUFFER,      1,
		GLX_ALPHA_SIZE,        hints.rgba_size.a,
		GLX_DEPTH_SIZE,        hints.depth,
		GLX_STENCIL_SIZE,      hints.stencil,
		GLX_STEREO,            hints.stereo,
		GLX_AUX_BUFFERS,       hints.aux_buffers,
		GLX_RED_SIZE,          hints.rgba_size.r,
		GLX_GREEN_SIZE,        hints.rgba_size.g,
		GLX_BLUE_SIZE,         hints.rgba_size.b,
		GLX_ACCUM_RED_SIZE,    hints.accum_size.r,
		GLX_ACCUM_GREEN_SIZE,  hints.accum_size.g,
		GLX_ACCUM_BLUE_SIZE,   hints.accum_size.b,
		GLX_ACCUM_ALPHA_SIZE,  hints.accum_size.a,
	});

	if (hints.srgb)
	{
		if (opengl_extension_is_supported_platform("GLX_ARB_framebuffer_sRGB")) stack.push_all({ GLX_FRAMEBUFFER_SRGB_CAPABLE_ARB, (int)hints.srgb });
		if (opengl_extension_is_supported_platform("GLX_EXT_framebuffer_sRGB")) stack.push_all({ GLX_FRAMEBUFFER_SRGB_CAPABLE_EXT, (int)hints.srgb });
	}

	stack.push_all({0, 0});

	int fbcount;
	GLXFBConfig* fbc = _glx_choose_fb_config_fn(ctx.display, xDefaultScreen(ctx.display), stack.array_view(), &fbcount);
	if (!fbc || !fbcount) return gfx::GLX_VISUAL_CONFIGS_NOT_FOUND~;

	int best_fbc_idx = -1;
	int best_depth = 0;
	int best_samples = 0;
	for (int i = 0; i < fbcount; i++)
	{
		XVisualInfo* vi = _glx_get_visual_from_fb_config_fn(ctx.display, fbc[i]);
		if (vi == null) continue;
		int samp_buf, samples;
		_glx_get_fb_config_attrib_fn(ctx.display, fbc[i], GLX_SAMPLE_BUFFERS, &samp_buf);
		_glx_get_fb_config_attrib_fn(ctx.display, fbc[i], GLX_SAMPLES, &samples);
		if (best_fbc_idx == -1) best_fbc_idx = i;
		if ((!transparent || vi.depth == 32) && best_depth == 0) { best_fbc_idx = i; best_depth = vi.depth; }
		if ((!transparent || vi.depth == 32) && samples <= hints.samples && samples > best_samples) { best_fbc_idx = i; best_depth = vi.depth; best_samples = samples; }
		xFree(vi);
	}
	if (best_fbc_idx == -1) return gfx::GLX_NO_VALID_VISUAL~;

	GLXFBConfig best_fbc = fbc[best_fbc_idx];
	XVisualInfo* vi = _glx_get_visual_from_fb_config_fn(ctx.display, best_fbc);
	xFree(fbc);
	XVisualInfo visual = *vi;
	xFree(vi);

	_create_window(visual, name, win.internal.flags, win)!;
	win.set_name(name);

	if (win.internal.flags.hide_mouse)
	{
		win.show_mouse(false);
	}
	else if (win.internal.mouse)
	{
		win.set_mouse(win.internal.mouse);
	}

	if (show_window) win.show();

	stack.clear();
	int mask = 0;
	switch (hints.profile)
	{
		case ES:                    mask |= GLX_CONTEXT_ES_PROFILE_BIT_EXT;
		case COMPATIBILITY:         mask |= GLX_CONTEXT_COMPATIBILITY_PROFILE_BIT_ARB;
		default:                    mask |= GLX_CONTEXT_CORE_PROFILE_BIT_ARB;
	}
	stack.push_all({ GLX_CONTEXT_PROFILE_MASK_ARB, mask });
	if (hints.minor || hints.major)
	{
		stack.push_all({ GLX_CONTEXT_MAJOR_VERSION_ARB, hints.major, GLX_CONTEXT_MINOR_VERSION_ARB, hints.minor });
	}

	if (opengl_extension_is_supported_platform("GLX_ARB_context_flush_control"))
	{
		switch (hints.release_behavior)
		{
			case FLUSH:
				stack.push_all({ GLX_CONTEXT_RELEASE_BEHAVIOR_ARB, GLX_CONTEXT_RELEASE_BEHAVIOR_FLUSH_ARB });
			case NONE:
				stack.push_all({ GLX_CONTEXT_RELEASE_BEHAVIOR_ARB, GLX_CONTEXT_RELEASE_BEHAVIOR_NONE_ARB });
		}
	}

	int gl_flags = 0;
	if (hints.debug) gl_flags |= GLX_CONTEXT_DEBUG_BIT_ARB;
	if (hints.profile == FORWARD_COMPATIBILITY) gl_flags |= GLX_CONTEXT_FORWARD_COMPATIBLE_BIT_ARB;
	if (hints.robustness && opengl_extension_is_supported_platform("GLX_ARB_create_context_robustness")) gl_flags |= GLX_CONTEXT_ROBUST_ACCESS_BIT_ARB;
	if (gl_flags != 0) stack.push_all({ GLX_CONTEXT_FLAGS_ARB, gl_flags });

	if (opengl_extension_is_supported_platform("GLX_ARB_create_context_no_error")) stack.push_all({ GLX_CONTEXT_OPENGL_NO_ERROR_ARB, (int)hints.no_error });

	stack.push_all({0, 0});

	GLXContext glx_ctx = null;
	if (hints.share) glx_ctx = hints.share.ctx;

	if (!_glx_create_context_attribs_arb_fn)
	{
		log::warn("Failed to load proc address 'glXCreateContextAttribsARB', loading a generic OpenGL context.", category: log::CATEGORY_VIDEO);
		win.src.ctx.native.ctx = _glx_create_context_fn(ctx.display, &visual, glx_ctx, X_TRUE);
	}
	else
	{
		ctx.x11_error = null;
		win.src.ctx.native.ctx = _glx_create_context_attribs_arb_fn(ctx.display, best_fbc, glx_ctx, X_TRUE, stack.array_view());
		if (ctx.x11_error || !win.src.ctx.native.ctx)
		{
			log::warn("Failed to create an OpenGL context with AttribsARB, loading a generic OpenGL context.", category: log::CATEGORY_VIDEO);
			win.src.ctx.native.ctx = _glx_create_context_fn(ctx.display, &visual, glx_ctx, X_TRUE);
		}
	}

	win.src.ctx.native.window = (void*)_glx_create_window_fn(ctx.display, best_fbc, win.src.window, null);
	_glx_make_current_fn(ctx.display, (GLXWindow)win.src.ctx.native.window, win.src.ctx.native.ctx);
	log::info("OpenGL context initalized.", category: log::CATEGORY_VIDEO);
	gfx::_window_set_opengl_swap_interval(win, 0);
}

fn void window_make_current_opengl_context(GfxWindow* win)
{
	if (!win)
	{
		_glx_make_current_fn(ctx.display, 0, null);
	}
	else
	{
		_glx_make_current_fn(ctx.display, (GLXWindow)win.src.ctx.native.window, win.src.ctx.native.ctx);
	}
}

fn void window_opengl_swap_buffers(GfxWindow* win)
{
	_glx_swap_buffers_fn(ctx.display, (GLXWindow)win.src.ctx.native.window);
	_handle_present(win);
}

fn void window_release_opengl_context_platform(GfxWindow* win, GfxGlContext* gl_ctx)
{

	if (_glx_get_current_context_fn() == gl_ctx.ctx)
	{
		window_make_current_opengl_context(null);
	}
	if ((GLXWindow)gl_ctx.window != win.src.window) _glx_destroy_window_fn(ctx.display, (GLXWindow)gl_ctx.window);
	_glx_destroy_context_fn(ctx.display, gl_ctx.ctx);
	if (win.src.ctx.native == gl_ctx) win.src.ctx.native = null;
}

fn void? window_set_opengl_swap_interval(GfxWindow* win, int swap_interval)
{
	if (!win.src.ctx.native)
	{
		log::warn("The swap interval can't be set, the window has no OpenGL context.", category: log::CATEGORY_VIDEO);
		return gfx::GL_CONTEXT_NOT_ACTIVE~;
	}
	if (_glx_swap_interval_ext_fn)
	{
		// This one takes the drawable, so the context does not have to be current.
		_glx_swap_interval_ext_fn(ctx.display, (GLXWindow)win.src.ctx.native.window, swap_interval);
		return;
	}
	if (!_glx_swap_interval_mesa_fn && !_glx_swap_interval_sgi_fn)
	{
		log::warn("The swap interval can't be set, none of GLX_EXT_swap_control, GLX_MESA_swap_control and GLX_SGI_swap_control is available.", category: log::CATEGORY_VIDEO);
		return gfx::OPERATION_NOT_SUPPORTED~;
	}
	// The other two set the interval of the current context, which has to be the one of this window.
	GLXContext current = _glx_get_current_context_fn();
	if (!current)
	{
		log::warn("The swap interval can't be set, no OpenGL context is current.", category: log::CATEGORY_VIDEO);
		return gfx::GL_CONTEXT_NOT_FOUND~;
	}
	if (current != win.src.ctx.native.ctx)
	{
		log::warn("The swap interval is set for the current context, which is not the one of the window.", category: log::CATEGORY_VIDEO);
		return gfx::GL_CONTEXT_NOT_ACTIVE~;
	}
	if (_glx_swap_interval_mesa_fn)
	{
		int error = _glx_swap_interval_mesa_fn(swap_interval);
		if (error)
		{
			log::warn("glXSwapIntervalMESA(%d) failed with %d.", swap_interval, error, category: log::CATEGORY_VIDEO);
			return gfx::GENERAL_ERROR~;
		}
		return;
	}
	// SGI doesn't accept an interval below 1, so with only this one vsync can't be disabled.
	if (swap_interval < 1)
	{
		log::warn("GLX_SGI_swap_control can't disable vsync, the swap interval has to be 1 or more.", category: log::CATEGORY_VIDEO);
		return gfx::OPERATION_NOT_SUPPORTED~;
	}
	int error = _glx_swap_interval_sgi_fn(swap_interval);
	if (error)
	{
		log::warn("glXSwapIntervalSGI(%d) failed with %d.", swap_interval, error, category: log::CATEGORY_VIDEO);
		return gfx::GENERAL_ERROR~;
	}
}

// Vulkan

fn VkSurfaceKHR? window_create_vulkan_surface(GfxWindow* win, VkInstance instance) @private
{
	VkSurfaceKHR surface;
	VkCreateSurfaceKHRProc proc = (VkCreateSurfaceKHRProc)gfx::_get_instance_proc_vulkan(instance, "vkCreateXlibSurfaceKHR");
	if (!proc) return gfx::VULKAN_NOT_LOADED~;
	VkXlibSurfaceCreateInfoKHR create_info = {
		.sType = gfx::VK_STRUCTURE_TYPE_XLIB_SURFACE_CREATE_INFO_KHR,
		.dpy = ctx.display,
		.window = win.src.window
	};
	if (proc(instance, &create_info, null, &surface)) return gfx::SURFACE_CREATION_FAILED~;
	return surface;
}

// Window WGPU

fn WGPUSurface? window_create_wgpu_surface(GfxWindow* window, WGPUInstance instance)
{
	WgpuSurfaceSourceXlibWindow from_xlib;
	from_xlib.chain.next = null;
	from_xlib.chain.sType = gfx::WGPU_STYPE_SURFACE_SOURCE_XLIB_WINDOW;
	from_xlib.display = ctx.display;
	from_xlib.window = window.src.window;
	WgpuSurfaceDescriptor surface_desc;
	surface_desc.nextInChain = (WgpuChainedStruct*)&from_xlib;
	return gfx::wgpuInstanceCreateSurface(instance, &surface_desc) ?: gfx::SURFACE_CREATION_FAILED~;
}

// --- Clipboard

fn GfxDataTransfer? read_clipboard(Allocator allocator, GfxDataTransferType type)
{
	if (type != TEXT) return gfx::CLIPBOARD_DID_NOT_CONTAIN_TYPE~;
	if (_owns_selection()) return gfx::_read_own_clipboard(allocator);

	X11SelectionPaste paste = _start_paste()!;
	defer _end_paste(&paste);
	Clock start = clock::now();
	Posix_pollfd readable = { .fd = xConnectionNumber(ctx.display), .events = os::POLLIN };
	while (true)
	{
		XEvent event;
		int event_type = paste.is_incremental ? PROPERTY_NOTIFY : SELECTION_NOTIFY;
		if (xCheckTypedWindowEvent(ctx.display, paste.window, event_type, &event))
		{
			if (_continue_paste(&paste, &event)!) return gfx::_pasted_text(paste.bytes.array_view(), allocator);
			continue;
		}
		long remaining_ms = gfx::READ_CLIPBOARD_TIMEOUT_MS - start.to_now().to_ms();
		if (remaining_ms <= 0) return gfx::CLIPBOARD_COULD_NOT_BE_OPENED~;
		os::poll(&readable, 1, (CInt)remaining_ms);
	}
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
	X11SelectionPaste? paste = _start_paste();
	if (catch err = paste)
	{
		gfx::@set_clipboard_reply(err~);
		return;
	}
	ctx.selection_paste = paste;
}

fn bool _owns_selection() @local => xGetSelectionOwner(ctx.display, ctx.clipboard_atom) == ctx.helper_window;

fn XWindow _create_property_window() @local
{
	XSetWindowAttributes attributes = { .event_mask = PROPERTY_CHANGE_MASK };
	return xCreateWindow(ctx.display, xDefaultRootWindow(ctx.display), 0, 0, 1, 1, 0, 0,
		2 /* InputOnly */, xDefaultVisual(ctx.display, xDefaultScreen(ctx.display)), CW_EVENT_MASK, &attributes);
}

<*
 Ask the owner of the clipboard for its text.

 Every paste has its own window, so a late answer to an older request is never mistaken
 for this one.
*>
fn X11SelectionPaste? _start_paste() @local
{
	XWindow window = _create_property_window();
	if (!window) return gfx::CLIPBOARD_COULD_NOT_BE_OPENED~;
	xConvertSelection(ctx.display, ctx.clipboard_atom, ctx.utf8_string, ctx.xsel_data, window, 0);
	xFlush(ctx.display);

	X11SelectionPaste paste = { .window = window, .last_progress = clock::now() };
	paste.bytes.init(mem);
	return paste;
}

<*
 Handle an event of the window the clipboard is pasted into.

 @param [&inout] paste
 @param [&in] event

 @return "True when everything has arrived"
*>
fn bool? _continue_paste(X11SelectionPaste* paste, XEvent* event) @local
{
	switch (event.type)
	{
		case PROPERTY_NOTIFY:
			if (!paste.is_incremental || event.xproperty.atom != ctx.xsel_data) return false;
			if (event.xproperty.state != 0 /* PropertyNewValue */) return false;
		case SELECTION_NOTIFY:
			paste.is_answered = true;
			if (!event.xselection.property) return gfx::CLIPBOARD_DID_NOT_CONTAIN_TYPE~;
		default:
			return false;
	}

	Atom type;
	int format;
	CULong count, bytes_after;
	char* data;
	// Deleting the property asks the owner for the next part.
	xGetWindowProperty(ctx.display, paste.window, ctx.xsel_data, 0, ~0, 1, 0, &type, &format, &count, &bytes_after, &data);
	xFlush(ctx.display);
	defer if (data) xFree(data);
	paste.last_progress = clock::now();
	if (!type) return false;
	if (type == ctx.incr)
	{
		paste.is_incremental = true;
		paste.is_answered = false;
		return false;
	}
	if (format != 8) return gfx::CLIPBOARD_DID_NOT_CONTAIN_TYPE~;
	paste.bytes.push_all(data[:count]);
	paste.is_answered = !paste.is_incremental || !count;
	return paste.is_answered;
}

fn void _end_paste(X11SelectionPaste* paste) @local
{
	if (!paste.window) return;
	// A slow program would get an X error, usually fatal, when it answers a destroyed window.
	if (paste.is_answered) xDestroyWindow(ctx.display, paste.window);
	paste.bytes.free();
	*paste = {};
}

fn void _handle_requested_paste(XEvent* event) @local
{
	X11SelectionPaste* paste = &ctx.selection_paste;
	bool? is_complete = _continue_paste(paste, event);
	if (catch err = is_complete)
	{
		gfx::@set_clipboard_reply(err~);
	}
	else if (is_complete)
	{
		gfx::@set_clipboard_reply(gfx::_pasted_text(paste.bytes.array_view(), mem));
	}
	else
	{
		return;
	}
	_end_paste(paste);
}

fn void _expire_selections() @local
{
	if (ctx.selection_paste.window && !gfx::_transfer_ms_left(ctx.selection_paste.last_progress))
	{
		gfx::@set_clipboard_reply(gfx::CLIPBOARD_COULD_NOT_BE_OPENED~);
		_end_paste(&ctx.selection_paste);
	}
	foreach_r (idx, &transfer : ctx.selection_transfers)
	{
		if (!gfx::_transfer_ms_left(transfer.last_progress)) _end_transfer(idx);
	}
}

fn void? write_clipboard(GfxDataTransfer* data)
{
	xSetSelectionOwner(ctx.display, ctx.clipboard_atom, ctx.helper_window, 0);
	if (xGetSelectionOwner(ctx.display, ctx.clipboard_atom) != ctx.helper_window)
	{
		return gfx::COULD_NOT_OWN_X11_CLIPBOARD~;
	}

	if (gfx::_gfx.unix_clipboard)
	{
		free(gfx::_gfx.unix_clipboard);
		gfx::_gfx.unix_clipboard = null;
	}

	gfx::_gfx.unix_clipboard = mem::new_with_padding(GfxDataTransfer, data.text.len);
	char* data_ptr = (char*)gfx::_gfx.unix_clipboard + GfxDataTransfer::size;
	data_ptr[:data.text.len] = data.text[..];
	gfx::_gfx.unix_clipboard.text = (String)data_ptr[:data.text.len];
	gfx::_gfx.unix_clipboard.type = TEXT;
}

// --- GfxSurface

fn void? surface_init(GfxSurface* surface, void* data, int w, int h, GfxFormat format, GfxWindow* window)
{
	if (!window) window = gfx::_gfx.root;
	surface.data = data;
	surface.size = { w, h };
	surface.format = format;

	XWindowAttributes attrs;
	if (!xGetWindowAttributes(ctx.display, window.src.window, &attrs)) return gfx::SURFACE_CREATION_FAILED~;
	defer catch surface.release();
	surface.native.bitmap = xCreateImage(ctx.display, attrs.visual, (uint)attrs.depth, 2 /* ZPixmap */, 0, null, ...(uint[<2>])surface.size, 32, 0);
	if (!surface.native.bitmap) return gfx::SURFACE_CREATION_FAILED~;
	surface.native.buffer = malloc((sz)w * h * 4);
	((XImageHeader*)surface.native.bitmap).data = surface.native.buffer;
	surface.native.format = _image_get_format(surface.native.bitmap);

}

fn void surface_release(GfxSurface* surface)
{
	if (!surface.data) return;
	if (surface.native.bitmap)
	{
		((XImageHeader*)surface.native.bitmap).data = null;
		xDestroyImage(surface.native.bitmap);
	}
	if (surface.native.buffer) free(surface.native.buffer);
	*surface = {};
}

// --- Vulkan

fn bool get_vulkan_physical_device_presentation_support(VkInstance instance, VkPhysicalDevice physical_device, uint queue_family_index)
{
	VkGetPhysicalDeviceXlibPresentationSupportKHRProc proc = gfx::_get_instance_proc_vulkan(instance, "vkGetPhysicalDeviceXlibPresentationSupportKHR");
	if (!proc) return false;
	XVisual* visual = xDefaultVisual(ctx.display, xDefaultScreen(ctx.display));
	uint out = proc(physical_device, queue_family_index, ctx.display, xVisualIDFromVisual(visual));
	return out != 0;
}

// --- Opengl

fn void* get_current_opengl_context() => _glx_get_current_context_fn();

fn void* get_opengl_proc(ZString procname)
{
	if (!gfx::_gfx.gl.get_proc_addr_fn) return null;
	return gfx::_gfx.gl.get_proc_addr_fn(procname);
}

fn void? load_opengl()
{
	if (gfx::_gfx.gl.native_handle && gfx::_gfx.gl.get_proc_addr_fn) return;
	gfx::_gfx.gl.native_handle = os::dlopen_any("libGLX.so.0", "libGL.so.1", "libGL.so") ?? gfx::MISSING_OPENGL_LIB~!;
	gfx::_gfx.gl.get_proc_addr_fn         = os::dlsym(gfx::_gfx.gl.native_handle, "glXGetProcAddress") ?: gfx::MISSING_GL_GET_PROC_ADDR~!;
	_glx_choose_visual_fn                = os::dlsym(gfx::_gfx.gl.native_handle, "glXChooseVisual");
	_glx_create_context_fn               = os::dlsym(gfx::_gfx.gl.native_handle, "glXCreateContext");
	_glx_make_current_fn                 = os::dlsym(gfx::_gfx.gl.native_handle, "glXMakeCurrent");
	_glx_get_current_context_fn          = os::dlsym(gfx::_gfx.gl.native_handle, "glXGetCurrentContext");
	_glx_swap_buffers_fn                 = os::dlsym(gfx::_gfx.gl.native_handle, "glXSwapBuffers");
	_glx_get_visual_from_fb_config_fn    = os::dlsym(gfx::_gfx.gl.native_handle, "glXGetVisualFromFBConfig");
	_glx_get_fb_config_attrib_fn         = os::dlsym(gfx::_gfx.gl.native_handle, "glXGetFBConfigAttrib");
	_glx_get_proc_address_arb_fn         = os::dlsym(gfx::_gfx.gl.native_handle, "glXGetProcAddressARB");
	_glx_choose_fb_config_fn             = os::dlsym(gfx::_gfx.gl.native_handle, "glXChooseFBConfig");
	_glx_destroy_context_fn              = os::dlsym(gfx::_gfx.gl.native_handle, "glXDestroyContext");
	_glx_create_window_fn                = os::dlsym(gfx::_gfx.gl.native_handle, "glXCreateWindow");
	_glx_destroy_window_fn               = os::dlsym(gfx::_gfx.gl.native_handle, "glXDestroyWindow");
	_glx_query_extensions_string_fn      = os::dlsym(gfx::_gfx.gl.native_handle, "glXQueryExtensionsString");
	// The extension functions are not symbols of libGLX: libglvnd only exports the core ones, so they have to be asked for.
	if (opengl_extension_is_supported_platform("GLX_ARB_create_context"))
	{
		_glx_create_context_attribs_arb_fn = get_opengl_proc("glXCreateContextAttribsARB");
	}
	if (opengl_extension_is_supported_platform("GLX_EXT_swap_control"))
	{
		_glx_swap_interval_ext_fn = (GlxSwapIntervalEXTProc)get_opengl_proc("glXSwapIntervalEXT");
	}
	if (opengl_extension_is_supported_platform("GLX_MESA_swap_control"))
	{
		_glx_swap_interval_mesa_fn = (GlxSwapIntervalNativeProc)get_opengl_proc("glXSwapIntervalMESA");
	}
	if (opengl_extension_is_supported_platform("GLX_SGI_swap_control"))
	{
		_glx_swap_interval_sgi_fn = (GlxSwapIntervalNativeProc)get_opengl_proc("glXSwapIntervalSGI");
	}
}

fn bool opengl_extension_is_supported_platform(String extension)
{
	ZString extensions = _glx_query_extensions_string_fn(ctx.display, xDefaultScreen(ctx.display));
	return extensions && gfx::_extension_is_in_list(extensions.str_view(), extension);
}

// --- Keys

fn void init_keycodes_platform()
{
	gfx::_init_unix_keycodes();
}

fn GfxKey physical_to_mapped_key(GfxKey key)
{
	KeyCode keycode = (KeyCode)key.to_api();
	// Level 0 is the key without modifiers, in the keyboard group that is active.
	XkbStateRec state;
	int group = xkbGetState(ctx.display, XKB_USE_CORE_KBD, &state) == 0 ? (int)state.group : 0;
	KeySym sym = xkbKeycodeToKeysym(ctx.display, keycode, group, 0);
	// Only printable ASCII is a mapped key: a GfxKey above 127 is a special key.
	if (sym >= 32 && sym < 128) return (GfxKey)sym;

	switch (sym)
	{
		case XK_BACK_SPACE: return BACK_SPACE;
		case XK_TAB: return TAB;
		case XK_RETURN: return ENTER;
		case XK_ESCAPE: return ESCAPE;
		case XK_DELETE: return DELETE;
		case XK_F1: return F1; case XK_F2: return F2; case XK_F3: return F3;
		case XK_F4: return F4; case XK_F5: return F5; case XK_F6: return F6;
		case XK_F7: return F7; case XK_F8: return F8; case XK_F9: return F9;
		case XK_F10: return F10; case XK_F11: return F11; case XK_F12: return F12;
		case XK_F13: return F13; case XK_F14: return F14; case XK_F15: return F15;
		case XK_F16: return F16; case XK_F17: return F17; case XK_F18: return F18;
		case XK_F19: return F19; case XK_F20: return F20; case XK_F21: return F21;
		case XK_F22: return F22; case XK_F23: return F23; case XK_F24: return F24;
		case XK_F25: return F25;
		case XK_SHIFT_L: return SHIFT_L; case XK_SHIFT_R: return SHIFT_R;
		case XK_CONTROL_L: return CONTROL_L; case XK_CONTROL_R: return CONTROL_R;
		case XK_ALT_L: return ALT_L; case XK_ALT_R: return ALT_R;
		case XK_SUPER_L: return SUPER_L; case XK_SUPER_R: return SUPER_R;
		case XK_CAPS_LOCK: return CAPS_LOCK;
		case XK_NUM_LOCK: return NUM_LOCK;
		case XK_SCROLL_LOCK: return SCROLL_LOCK;
		case XK_UP: return UP; case XK_DOWN: return DOWN;
		case XK_LEFT: return LEFT; case XK_RIGHT: return RIGHT;
		case XK_HOME: return HOME; case XK_END: return END;
		case XK_PAGE_UP: return PAGE_UP; case XK_PAGE_DOWN: return PAGE_DOWN;
		case XK_INSERT: return INSERT;
		case XK_MENU: return MENU;
		case XK_PRINT: return PRINT_SCREEN;
		case XK_PAUSE: return PAUSE;
		default: break;
	}

	return key;
}

const int X_TRUE = 1;
const int X_FALSE = 0;
const int NONE = 0;
const int CURRENT_TIME = 0;
const uint XKB_USE_CORE_KBD = 0x0100;
const char SHIFT_MASK = 1 << 0;
const char LOCK_MASK = 1 << 1;
const char MOD2_MASK = 1 << 4;
const char MOD3_MASK = 1 << 5;


fn void? _create_window(XVisualInfo visual, String name, GfxWindowFlags flags, GfxWindow* win) @local
{
	if (!name) name = "C3GFX";
	// KeyPress | KeyRelease | ButtonPress | ButtonRelease | PointerMotion | StructureNotify | FocusChange |
	// LeaveWindow | EnterWindow | Exposure | VisibilityChange | PropertyChange
	CLong event_mask = (1 << 0) | (1 << 1) | (1 << 2) | (1 << 3) | (1 << 6) | (1 << 17) | (1 << 21) |
	(1 << 5) | (1 << 4) | (1 << 15) | (1 << 16) | (1 << 22);

	XSetWindowAttributes swa;
	win.src.parent = xDefaultRootWindow(ctx.display);

	Colormap cmap = xCreateColormap(ctx.display, win.src.parent, visual.visual, 0);
	swa.colormap = cmap;
	swa.event_mask = event_mask;
	swa.background_pixmap = 0;

	swa.bit_gravity = 1; // NorthWestGravity
	// valuemask: CWBorderPixel (1<<3) | CWBitGravity (1<<4) | CWColormap (1<<13) | CWEventMask (1<<11)
	win.src.window = xCreateWindow(ctx.display, win.src.parent, win.x, win.y, (uint)win.width, (uint)win.height,
	0, visual.depth, 1 /* InputOutput */, visual.visual, (1 << 3) | (1 << 4) | (1 << 13) | (1 << 11), &swa);
	// CWBorderPixel | CWColormap | CWEventMask
	if (!win.src.window) return gfx::X11_WINDOW_CREATION_FAILED~;

	// EWMH requires initial state to be set as a property before the first map.
	// Runtime state changes use ClientMessage requests to the window manager.
	Atom[3] states;
	int state_count = 0;
	if (flags.floating) states[state_count++] = ctx.net_wm_state_above;
	if (flags.maximize)
	{
		states[state_count++] = ctx.net_wm_state_maximized_vert;
		states[state_count++] = ctx.net_wm_state_maximized_horz;
	}
	if (state_count)
	{
		xChangeProperty(ctx.display, win.src.window, ctx.net_wm_state, 4 /* XA_ATOM */, 32, 0 /* PropModeReplace */, (char*)&states, state_count);
	}

	win.src.flash_end = {};
	xFreeColors(ctx.display, cmap, null, 0, 0);
	xSaveContext(ctx.display, win.src.window, ctx.context, (XPointer)win);
	win.src.gc = xCreateGC(ctx.display, win.src.window, 0, null);

	if (ctx.im != null)
	{
		XImCallback callback;
		callback.callback = &_ic_callback;
		callback.client_data = (XPointer)win;

		win.src.ic = xCreateIC(ctx.im, "inputStyle", (CULong)(0x0008 | 0x0400) /* XIMPreeditNothing | XIMStatusNothing */,
		"clientWindow", win.src.window, "focusWindow", win.src.window,
		"destroyCallback", &callback, (char*)null);
	}

	@pool()
	{
		XClassHint hint;
		hint.res_name = name.zstr_copy(tmem);
		hint.res_class = ctx.class_name.zstr_copy(tmem);
		xSetClassHint(ctx.display, win.src.window, &hint);
	};

	XWMHints hints;
	hints.flags = 1 << 1; // StateHint
	hints.initial_state = 1; // NormalState
	xSetWMHints(ctx.display, win.src.window, &hints);

	xSelectInput(ctx.display, win.src.window, event_mask);
	// Only advertise _NET_WM_SYNC_REQUEST when the counter is in place: a window that
	// claims the protocol but never acks leaves the WM waiting on every resize.
	bool resize_sync = ctx.resize_sync_enabled && flags.open_gl && _init_resize_sync(win);
	Atom[2] protocols;
	int protocol_count = 0;
	protocols[protocol_count++] = ctx.wm_delete_window;
	if (resize_sync) protocols[protocol_count++] = ctx.net_wm_sync_request;
	xSetWMProtocols(ctx.display, win.src.window, &protocols, protocol_count);
	win.set_name(name);
	xMoveWindow(ctx.display, win.src.window, win.x, win.y);

	if (flags.allow_dnd)
	{
		win.internal.flags.allow_dnd = true;
		char version = 5;
		xChangeProperty(ctx.display, win.src.window, ctx.xdnd_aware, 4, 32, 0, &version, 1);
	}

	win.src.bounds = win.bounds;
	xSetWindowBackground(ctx.display, win.src.window, 0);
	xClearWindow(ctx.display, win.src.window);
	xSetWindowBackgroundPixmap(ctx.display, win.src.window, 0);
}



fn void _init_xsync() @local
{
	ctx.xsync_available = false;
	if (!xsync_initialize_fn || !xsync_create_counter_fn || !xsync_set_counter_fn || !xsync_destroy_counter_fn) return;
	int opcode, event, error;
	if (!xQueryExtension(ctx.display, "SYNC", &opcode, &event, &error)) return;
	// Seeded with the version we would like; the server writes back what it has.
	int major = 5;
	int minor = 0;
	xsync_initialize_fn(ctx.display, &major, &minor);
	if (major < 3) return;
	ctx.xsync_available = true;
}

<*
 @require win != null
 @return "true if the counter was created and published on the window"
*>
fn bool _init_resize_sync(GfxWindow* win) @local
{
	win.src.counter = 0;
	win.src.resize_id = {};
	win.src.resize_in_progress = false;
	if (!ctx.xsync_available) return false;

	XSyncCounter counter = xsync_create_counter_fn(ctx.display, (XSyncValue){});
	if (!counter) return false;
	win.src.counter = counter;

	uint counter_id = (uint)counter;
	xChangeProperty(ctx.display, win.src.window, ctx.net_wm_sync_request_counter, XA_CARDINAL, 32, 0 /* PropModeReplace */, (char*)&counter_id, 1);
	return true;
}

<*
 @require win != null
*>
fn void _term_resize_sync(GfxWindow* win) @local
{
	if (!win.src.counter) return;
	xDeleteProperty(ctx.display, win.src.window, ctx.net_wm_sync_request_counter);
	xsync_destroy_counter_fn(ctx.display, win.src.counter);
	win.src.counter = 0;
	win.src.resize_id = {};
	win.src.resize_in_progress = false;
}

fn void _handle_sync_request(GfxWindow* win, XClientMessageEvent* event) @local
{
	win.src.resize_id.lo = (uint)event.data.l[2];
	win.src.resize_id.hi = (int)event.data.l[3];
	win.src.resize_in_progress = false;
}

fn void _handle_configure(GfxWindow* win) @local
{
	if (win.src.resize_id.lo || win.src.resize_id.hi) win.src.resize_in_progress = true;
}

fn void _handle_present(GfxWindow* win) @local
{
	if (!win.src.counter || !win.src.resize_in_progress) return;
	xsync_set_counter_fn(ctx.display, win.src.counter, win.src.resize_id);
	xFlush(ctx.display);
	win.src.resize_id = {};
	win.src.resize_in_progress = false;
}

fn void _query_raw_device(int device) @local
{
	ctx.raw_device = device;
	ctx.raw_axes = {};
	int count;
	XIDeviceInfo* info = xi_query_device_fn(ctx.display, device, &count);
	if (!info) return;
	defer xi_free_device_info_fn(info);
	XWindowAttributes root;
	xGetWindowAttributes(ctx.display, xDefaultRootWindow(ctx.display), &root);
	double[2] screen_size = { root.width, root.height };
	foreach (axis : info.classes[:info.num_classes])
	{
		if (axis.type != 2 /* XIValuatorClass */ || axis.number > 1) continue;
		if (axis.mode != 1 /* XIModeAbsolute */) continue;
		double range = axis.max - axis.min;
		ctx.raw_axes[axis.number] = { .absolute = true, .scale = range > 0 ? screen_size[axis.number] / range : 1 };
	}
}

fn void _handle_raw_motion(XIRawEvent* raw) @local
{
	if (raw.valuators.mask_len == 0) return;
	if (raw.sourceid != ctx.raw_device) _query_raw_device(raw.sourceid);
	Vec2 delta;
	int index;
	foreach (int i, &axis : ctx.raw_axes)
	{
		if (!xi_mask_is_set(raw.valuators.mask, i)) continue;
		double value = raw.raw_values[index++];
		if (!axis.absolute)
		{
			delta[i] = (float)value;
			continue;
		}
		if (axis.has_last) delta[i] = (float)((value - axis.last) * axis.scale);
		axis.last = value;
		axis.has_last = true;
	}
	if (!delta.x && !delta.y) return;
	foreach (win : gfx::_gfx.windows)
	{
		if (win.internal.is_collected || !win.internal.in_focus) continue;
		if (win.internal.raw_mouse || gfx::_gfx.raw_mouse) gfx::_raw_motion_callback(win, delta);
		return;
	}
}

fn void _handle_event() @local
{
	XEvent e;
	xNextEvent(ctx.display, &e);

	if (e.type == ctx.xrandr_event_base + 1 /* RRNotify */)
	{
		poll_monitors();
		return;
	}

	if (e.type == 30 /* SelectionRequest */)
	{
		_handle_clipboard_selection(&e);
		return;
	}

	if (ctx.selection_paste.window && e.xany.window == ctx.selection_paste.window)
	{
		_handle_requested_paste(&e);
		return;
	}

	if (e.type == PROPERTY_NOTIFY && _continue_transfer(&e)) return;

	if (e.type == 35 /* GenericEvent */)
	{
		if (e.xcookie.extension != ctx.xi_opcode || !xGetEventData(ctx.display, &e.xcookie)) return;
		if (e.xcookie.evtype == 17 /* XI_RawMotion */) _handle_raw_motion(e.xcookie.data);
		xFreeEventData(ctx.display, &e.xcookie);
		return;
	}

	GfxWindow* win = null;
	if (xFindContext(ctx.display, e.xany.window, ctx.context, (XPointer*)&win) != 0) return;

	if (win.src.flash_end != (Clock)0)
	{
		if (win.src.flash_end.to_now() > time::NANO_DURATION_ZERO || win.has_focus()) win.flash(CANCEL);
	}

	bool key_repeat = false;
	if (e.type == 3 /* KeyRelease */ && xEventsQueued(ctx.display, 1) != 0)
	{
		XEvent ne;
		xPeekEvent(ctx.display, &ne);
		if (ne.type == 2 /* KeyPress */ && e.xkey.time == ne.xkey.time && e.xkey.keycode == ne.xkey.keycode)
		{
			xNextEvent(ctx.display, &e);
			key_repeat = true;
		}
	}

	switch (e.type)
	{
		case 2: // KeyPress
			{
				if (!win.internal.enabled_events.key_pressed) return;
				GfxKey value = gfx::key_from_api(e.xkey.keycode);

				XkbStateRec state;
				xkbGetState(ctx.display, XKB_USE_CORE_KBD, &state);
				gfx::_key_update_key_mods(win, state.locked_mods & LOCK_MASK != 0, state.locked_mods & MOD2_MASK != 0, state.locked_mods & MOD3_MASK != 0);

				if (win.src.ic != null && xFilterEvent(&e, 0) == 0)
				{
					char[100] buffer;
					int status;
					sz count = xutf8LookupString(win.src.ic, &e.xkey, (char*)&buffer, 99, null, &status);
					if (status == 2 /* XLookupChars */ || status == 4 /* XLookupBoth */)
					{
						buffer[count] = 0;
						StringIterator iterator = ((ZString)&buffer).str_view().iterator();
						while (try c32 = iterator.next())
						{
							gfx::_key_char_callback(win, c32);
						}
					}
				}
				else
				{
					XWindow root_ret, child_ret;
					int root_x, root_y, win_x, win_y;
					uint mask;
					xQueryPointer(ctx.display, xDefaultRootWindow(ctx.display), &root_ret, &child_ret, &root_x, &root_y, &win_x, &win_y, &mask);
					KeySym sym = xkbKeycodeToKeysym(ctx.display, (KeyCode)e.xkey.keycode, 0, (mask & SHIFT_MASK) ? 1 : 0);

					if ((mask & LOCK_MASK) && sym >= 0x0061 /* XK_a */ && sym <= 0x007a /* XK_z */)
					{
						sym = (mask & SHIFT_MASK) ? sym + 32 : sym - 32;
					}
					if ((KeySym)(char)sym != sym) sym = 0;

					gfx::_key_char_callback(win, (uint)(char)sym);
				}

				gfx::_key_callback(win, value, win.internal.mod, key_repeat, true);
				break;
			}
		case 3: // KeyRelease
			{
				if (!win.internal.enabled_events.key_released) return;
				GfxKey value = gfx::key_from_api(e.xkey.keycode);

				XkbStateRec state;
				xkbGetState(ctx.display, XKB_USE_CORE_KBD, &state);
				gfx::_key_update_key_mods(win, state.locked_mods & LOCK_MASK != 0, state.locked_mods & MOD2_MASK != 0, state.locked_mods & MOD3_MASK != 0);

				gfx::_key_callback(win, value, win.internal.mod, false, false);
				break;
			}
		case 4: // ButtonPress
			{
				bool scroll = e.xbutton.button >= 4 && e.xbutton.button <= 7;
				Vec2 scroll_delta;
				GfxMouseButton value;
				switch (e.xbutton.button)
				{
					case 1: value = LEFT;
					case 2: value = MIDDLE;
					case 3: value = RIGHT;
					case 4: scroll_delta = { 0, 1 };
					case 5: scroll_delta = { 0, -1 };
					case 6: scroll_delta = { 1, 0 };
					case 7: scroll_delta = { -1, 0 };
					default: value = (GfxMouseButton)(e.xbutton.button - 1 - 4);
				}
				if (scroll)
				{
					gfx::_mouse_scroll_callback(win, scroll_delta);
					break;
				}
				gfx::_mouse_button_callback(win, value, true);
				break;
			}
		case 5: // ButtonRelease
			{
				if (e.xbutton.button >= 4 && e.xbutton.button <= 7) break;
				GfxMouseButton value;
				switch (e.xbutton.button)
				{
					case 1: value = LEFT;
					case 2: value = MIDDLE;
					case 3: value = RIGHT;
					default: value = (GfxMouseButton)(e.xbutton.button - 1 - 4);
				}
				gfx::_mouse_button_callback(win, value, false);
				break;
			}
		case 6: gfx::_mouse_motion_callback(win, { e.xmotion.x, e.xmotion.y }); // MotionNotify
		case 12: gfx::_window_refresh_callback(win, { e.xexpose.x, e.xexpose.y, e.xexpose.width, e.xexpose.height }); // Expose
		case 28: // PropertyNotify
			if (e.xproperty.state == 0 /* PropertyNewValue */ &&
				(e.xproperty.atom == ctx.wm_state || e.xproperty.atom == ctx.net_wm_state))
			{
				gfx::_window_check_mode_with_bounds(win, _window_bounds_from_server(win));
			}
		case 19: case 18: // MapNotify, UnmapNotify
			gfx::_window_check_mode_with_bounds(win, _window_bounds_from_server(win));
			break;
		case 33: // ClientMessage
			{
				// Both of these arrive as WM_PROTOCOLS messages carrying the protocol
				// atom in data.l[0]; checking the payload without the message type
				// would let any unrelated client message that happens to start with
				// the same value close the window.
				if (e.xclient.message_type == ctx.wm_protocols && e.xclient.format == 32)
				{
					if ((CULong)e.xclient.data.l[0] == ctx.wm_delete_window)
					{
						gfx::_window_close_callback(win);
						break;
					}
					if ((CULong)e.xclient.data.l[0] == ctx.net_wm_sync_request)
					{
						_handle_sync_request(win, &e.xclient);
						break;
					}
				}

				if (!(win.internal.flags.allow_dnd) || ctx.x11_version > 5 /* _XDND_VERSION */) return;

				GfxPoint drag;

				if (e.xclient.message_type == ctx.xdnd_enter)
				{
					CULong count;
					Atom* formats;
					Atom[3] real_formats;
					int list = (int)(e.xclient.data.l[1] & 1);

					ctx.x11_source = (XWindow)e.xclient.data.l[0];
					ctx.x11_version = (int)(e.xclient.data.l[1] >> 24);
					ctx.x11_format = 0;
					if (list)
					{
						Atom actual_type;
						int actual_format;
						CULong bytes_after;
						xGetWindowProperty(ctx.display, ctx.x11_source, ctx.xdnd_type_list, 0, ~0, 0, 4,
						&actual_type, &actual_format, &count, &bytes_after, (char**)&formats);
					}
					else
					{
						count = 0;
						for (sz i = 2; i < 2 + 3; i++)
						{
							if (e.xclient.data.l[i] != 0)
							{
								real_formats[count] = (CULong)e.xclient.data.l[i];
								count++;
							}
						}
						formats = (Atom*)&real_formats;
					}

					for (sz i = 0; i < (sz)count; i++)
					{
						switch (formats[i])
						{
							case ctx.xtext_uri_list:
								ctx.x11_transfer_type = FILE;
							case ctx.xtext_plain:
								ctx.x11_transfer_type = TEXT;	 
							default:
								continue;	
						}
						ctx.x11_format = (int)formats[i];
						break;
					}

					if (list != 0 && formats != null) xFree(formats);

					gfx::_data_drag_callback(win, ctx.x11_transfer_type, ENTER, drag);
				}
				else if (e.xclient.message_type == ctx.xdnd_position)
				{
					int xabs = (int)((e.xclient.data.l[2] >> 16) & 0xffff);
					int yabs = (int)(e.xclient.data.l[2] & 0xffff);
					XWindow dummy;
					int xpos, ypos;

					xTranslateCoordinates(ctx.display, xDefaultRootWindow(ctx.display), win.src.window,
					xabs, yabs, &xpos, &ypos, &dummy);

					drag = { xpos, ypos };

					gfx::_mouse_motion_callback(win, drag);

					XEvent reply;
					reply.type = 33; // ClientMessage
					reply.xclient.window = ctx.x11_source;
					reply.xclient.message_type = ctx.xdnd_status;
					reply.xclient.format = 32;
					reply.xclient.data.l[0] = (CLong)win.src.window;
					reply.xclient.data.l[2] = 0;
					reply.xclient.data.l[3] = 0;

					if (ctx.x11_format != 0)
					{
						reply.xclient.data.l[1] = 1;
						if (ctx.x11_version >= 2) reply.xclient.data.l[4] = (CLong)ctx.xdnd_action_copy;
					}

					xSendEvent(ctx.display, ctx.x11_source, 0, 0, &reply);
					xFlush(ctx.display);

					gfx::_data_drag_callback(win, ctx.x11_transfer_type, MOVE, drag);
				}
				else if (e.xclient.message_type == ctx.xdnd_leave)
				{
					gfx::_data_drag_callback(win, ctx.x11_transfer_type, EXIT, drag);
				}
				else if (e.xclient.message_type == ctx.xdnd_drop)
				{
					if (ctx.x11_format != 0)
					{
						Time_t time = ctx.x11_version >= 1 ? (Time_t)e.xclient.data.l[2] : 0; // CurrentTime
						xConvertSelection(ctx.display, ctx.xdnd_selection, (Atom)ctx.x11_format,
						ctx.xdnd_selection, win.src.window, time);
					}
					else if (ctx.x11_version >= 2)
					{
						XEvent reply;
						reply.type = 33; // ClientMessage
						reply.xclient.window = ctx.x11_source;
						reply.xclient.message_type = ctx.xdnd_finished;
						reply.xclient.format = 32;
						reply.xclient.data.l[0] = (CLong)win.src.window;
						reply.xclient.data.l[1] = 0;
						reply.xclient.data.l[2] = 0;

						xSendEvent(ctx.display, ctx.x11_source, 0, 0, &reply);
						xFlush(ctx.display);
					}
				}
				break;
			}
		case 31: // SelectionNotify
			{
				if (!win.internal.enabled_events.data_drop || e.xselection.property != ctx.xdnd_selection || !(win.internal.flags.allow_dnd)) return;

				char* data;
				CULong result;
				Atom actual_type;
				int actual_format;
				CULong bytes_after;

				xGetWindowProperty(ctx.display, e.xselection.requestor, e.xselection.property, 0, ~0, 0, e.xselection.target,
					&actual_type, &actual_format, &result, &bytes_after, &data);

				if (data)
				{
					if (result) gfx::_drop_url_data(win, data[:(sz)result]);
					xFree(data);
				}

				if (ctx.x11_version >= 2)
				{
					XEvent reply = {
						.type = 33, // ClientMessage
						.xclient.window = ctx.x11_source,
						.xclient.message_type = ctx.xdnd_finished,
						.xclient.format = 32,
						.xclient.data.l[0] = (CLong)win.src.window,
						.xclient.data.l[1] = (CLong)(result ? 1 : 0),
						.xclient.data.l[2] = (CLong)(result ? (CLong)ctx.xdnd_action_copy : 0),
					};
					xSendEvent(ctx.display, ctx.x11_source, 0, 0, &reply);
					xFlush(ctx.display);
				}
				break;
			}
		case 22: // ConfigureNotify
			{
				_handle_configure(win);
				if (e.xconfigure.width != win.src.width || e.xconfigure.height != win.src.height)
				{
					win.src.size = { e.xconfigure.width, e.xconfigure.height };
					gfx::_window_resized_callback(win, win.src.size);
				}
				GfxPoint configure = { e.xconfigure.x, e.xconfigure.y };

				// if the event came from the server and we're not a direct child of the root window then
				// we're using local coords which need to be translated into screen coords
				XWindow root = xDefaultRootWindow(ctx.display);
				if (e.xany.send_event == 0 && win.src.parent != root)
				{
					XWindow dummy;
					xTranslateCoordinates(ctx.display, win.src.parent, root, ...configure, &configure.x, &configure.y, &dummy);
				}

				if (configure != win.src.origin)
				{
					win.src.origin = configure;
					gfx::_window_moved_callback(win, configure);
				}
				gfx::_window_check_mode(win);
				return;
			}
		case 9: // FocusIn
			if (win.src.ic) xSetICFocus(win.src.ic);
			gfx::_window_focus_callback(win, true);
		case 10: // FocusOut
			if (win.src.ic) xUnsetICFocus(win.src.ic);
			gfx::_window_focus_callback(win, false);
		case 7: gfx::_mouse_notify_callback(win, { e.xcrossing.x, e.xcrossing.y }, true); // EnterNotify
		case 8: gfx::_mouse_notify_callback(win, win.internal.last_mouse, false); // LeaveNotify
		case 21: win.src.parent = e.xreparent.parent; // ReparentNotify
		default: break;
	}

	xFlush(ctx.display);
}

fn bool _wait_for_show_event(GfxWindow* win) @local
{
	Posix_pollfd fd = { .fd = xConnectionNumber(ctx.display), .events = os::POLLIN };
	XEvent dummy;
	Clock start = clock::now();

	while (!xCheckTypedWindowEvent(ctx.display, win.src.window, 15 /* VisibilityNotify */, &dummy))
	{
		Duration remaining = time::ms(100) - start.to_now().to_duration();
		if (remaining <= time::DURATION_ZERO) return false;
		fd.revents = 0;
		int ready = os::poll(&fd, 1, (CInt)max(remaining.to_ms(), 1));
		if (ready <= 0 || fd.revents & os::POLLIN == 0) return false;
	}
	return true;
}

fn void _toggle_maximized(GfxWindow* win, bool maximized) @local
{
	XEvent xev;
	xev.type = 33; // ClientMessage
	xev.xclient.window = win.src.window;
	xev.xclient.message_type = ctx.net_wm_state;
	xev.xclient.format = 32;
	xev.xclient.data.l[0] = (int)maximized;
	xev.xclient.data.l[1] = (CLong)ctx.net_wm_state_maximized_horz;
	xev.xclient.data.l[2] = (CLong)ctx.net_wm_state_maximized_vert;
	xSendEvent(ctx.display, xDefaultRootWindow(ctx.display), 0, (1 << 20) | (1 << 19), &xev);
}

fn void _get_visual_for_window(XVisualInfo* visual, bool transparent)
{
	visual.visual = xDefaultVisual(ctx.display, xDefaultScreen(ctx.display));
	visual.depth = xDefaultDepth(ctx.display, xDefaultScreen(ctx.display));
	if (transparent)
	{
		xMatchVisualInfo(ctx.display, xDefaultScreen(ctx.display), 32, 4 /* TrueColor */, visual);
		if (visual.depth != 32)
		{
			log::warn("Failed to load a 32-bit depth.", category: log::CATEGORY_VIDEO);
		}
	}
}

fn void _window_set_atom(GfxWindow* win, Atom net_atom, bool fullscreen) @local
{
	XEvent xev;
	xev.xclient.type = 33;
	xev.xclient.send_event = 1;
	xev.xclient.message_type = ctx.net_wm_state;
	xev.xclient.window = win.src.window;
	xev.xclient.format = 32;
	xev.xclient.data.l[0] = (int)fullscreen;
	xev.xclient.data.l[1] = (CLong)net_atom;
	xSendEvent(ctx.display, xDefaultRootWindow(ctx.display), 0, (1 << 19) | (1 << 20), &xev);
}

fn void _ic_callback(void* ic, void* client_data, void* call_data) @local
{
	GfxWindow* win = client_data;
	win.src.ic = null;
}

fn void _x11_im_callback(void* im, void* client_data, void* call_data)
{
	ctx.im = null;
}

fn void _x11_im_init_callback(XDisplay* d, XPointer client_data, XPointer call_data)
{
	if (ctx.im != null) return;

	ctx.im = xOpenIM(ctx.display, null, null, null);
	if (ctx.im == null) return;

	bool found = false;
	XImStyles* styles = null;

	if (xGetIMValues(ctx.im, "queryInputStyle", &styles, (char*)null) != null)
	{
		found = false;
	}
	else
	{
		for (uint i = 0; i < styles.count_styles; i++)
		{
			if (styles.supported_styles[i] == (0x0008 | 0x0400) /* XIMPreeditNothing | XIMStatusNothing */)
			{
				found = true;
				break;
			}
		}
		xFree(styles);
	}

	if (!found)
	{
		xCloseIM(ctx.im);
		ctx.im = null;
		return;
	}

	XImCallback callback;
	callback.callback = &_x11_im_callback;
	callback.client_data = null;
	xSetIMValues(ctx.im, "destroyCallback", &callback, (char*)null);
}

fn String _window_name(XWindow window) @local
{
	Atom actual_type;
	int actual_format;
	CULong nitems, bytes_after;
	char* data;
	int status = xGetWindowProperty(ctx.display, window, ctx.net_wm_name, 0, ~0, 0, ctx.utf8_string, &actual_type, &actual_format, &nitems, &bytes_after, &data);
	if (status || !data) return "";
	defer xFree(data);
	return ((String)data[:(sz)nitems]).tcopy();
}

fn int _error_handler(XDisplay* display, XErrorEvent* ev) @local
{
	char[512] error_text;
	xGetErrorText(display, ev.error_code, (char*)&error_text, 512);
	log::warn("X Error callback :%s", (ZString)&error_text, category: log::CATEGORY_VIDEO);
	ctx.x11_error = ev;
	return 0;
}

fn void* _get_mode(XRRCrtcInfo* ci, XRRScreenResources* res, RRMode mode, GfxMonitorMode* found_mode) @local
{
	XRRModeInfoNative* mi = null;
	for (int j = 0; j < res.nmode; j++) if (res.modes[j].id == mode) mi = &res.modes[j];
	if (!mi) return null;

	found_mode.size = { (int)mi.width, (int)mi.height };
	if (ci.rotation == 4 || ci.rotation == 8) // RR_Rotate_90 / RR_Rotate_270
	{
		found_mode.size = found_mode.size.yx;
	}

	gfx::_split_bpp((uint)xDefaultDepth(ctx.display, xDefaultScreen(ctx.display)), found_mode);
	found_mode.src = (void*)(uptr)mode;
	found_mode.refresh_rate = 0;
	if (mi.hTotal == 0 || mi.vTotal == 0) return mi;

	uint v_total = mi.vTotal;
	int numerator = (int)mi.dotClock;
	int denominator = (int)(mi.hTotal * v_total);
	if (denominator <= 0) denominator = 1;
	float refresh_rate = (float)numerator / (float)denominator;
	found_mode.refresh_rate = (float)((int)(refresh_rate * 100 + 0.5f)) / 100.0f;
	return mi;
}

fn void _get_system_content_dpi(float* dpi) @local
{
	if (dpi == null) return;
	float dpi_output = 96.0f;
	ZString rms = xResourceManagerString(ctx.display);
	if (rms == null) return;
	void* db = xrmGetStringDatabase(rms);
	if (db == null) return;
	ZString type = null;
	// xrmGetResource's value-out parameter is a small {len,addr} struct; omitted here.
	xrmDestroyDatabase(db);
	*dpi = dpi_output;
}

fn void _handle_clipboard_selection(XEvent* event) @local
{
	XSelectionRequestEvent* request = &event.xselectionrequest;
	bool is_converted = true;

	if (request.target == ctx.targets)
	{
		Atom[4] targets = {ctx.targets, ctx.multiple, ctx.utf8_string, XA_STRING};
		xChangeProperty(ctx.display, request.requestor, request.property, 4 /* XA_ATOM */, 32, 0, (char*)&targets, 4);
	}
	else if (request.target == ctx.multiple)
	{
		Atom* targets = null;
		Atom actual_type;
		int actual_format;
		CULong count, bytes_after;
		xGetWindowProperty(ctx.display, request.requestor, request.property, 0, ~0, 0, ctx.atom_pair,
		&actual_type, &actual_format, &count, &bytes_after, (char**)&targets);

		for (CULong i = 0; i < count; i += 2)
		{
			if (!_send_selection(request.requestor, targets[i + 1], targets[i])) targets[i + 1] = 0; // None
		}

		xChangeProperty(ctx.display, request.requestor, request.property, ctx.atom_pair, 32, 0, (char*)targets, (int)count);
		xFlush(ctx.display);
		xFree(targets);
	}
	else if (request.target == ctx.save_targets)
	{
		xChangeProperty(ctx.display, request.requestor, request.property, 0, 32, 0, null, 0);
	}
	else
	{
		is_converted = _send_selection(request.requestor, request.property, request.target);
	}

	XEvent reply;
	reply.type = SELECTION_NOTIFY;
	reply.xselection.property = is_converted ? request.property : 0;
	reply.xselection.display = request.display;
	reply.xselection.requestor = request.requestor;
	reply.xselection.selection = request.selection;
	reply.xselection.target = request.target;
	reply.xselection.time = request.time;
	xSendEvent(ctx.display, request.requestor, 0, 0, &reply);
	xFlush(ctx.display);
}

<*
 Largest piece of text to put in a property, as the server limits the size of a request.
*>
fn sz _max_property_size() @local
{
	// Both sizes are in units of 4 bytes, so this is a quarter of the limit.
	return xExtendedMaxRequestSize(ctx.display) ?: xMaxRequestSize(ctx.display);
}

fn bool _send_selection(XWindow requestor, Atom property, Atom target) @local
{
	if (!gfx::_gfx.unix_clipboard || (target != ctx.utf8_string && target != XA_STRING)) return false;
	// The receiver may have given up on an earlier paste, or be a new one with a reused window id.
	foreach_r (idx, &transfer : ctx.selection_transfers)
	{
		if (transfer.requestor == requestor && transfer.property == property) _end_transfer(idx);
	}
	String text = gfx::_gfx.unix_clipboard.text;
	if (text.len <= _max_property_size())
	{
		xChangeProperty(ctx.display, requestor, property, target, 8, 0, text, text.len);
		return true;
	}
	String copy = text.copy(mem);
	ctx.selection_transfers.push({
		.requestor = requestor,
		.property = property,
		.target = target,
		.text = copy,
		.unsent = copy,
		.last_progress = clock::now()
	});
	xSelectInput(ctx.display, requestor, PROPERTY_CHANGE_MASK);
	CLong size = text.len;
	xChangeProperty(ctx.display, requestor, property, ctx.incr, 32, 0, (char*)&size, 1);
	return true;
}

<*
 Send the next part of a large text once the receiver has deleted the previous one.

 @return "True if the event belonged to a transfer"
*>
fn bool _continue_transfer(XEvent* event) @local
{
	foreach (idx, &transfer : ctx.selection_transfers)
	{
		if (transfer.requestor != event.xproperty.window || transfer.property != event.xproperty.atom) continue;
		if (event.xproperty.state != 1 /* PropertyDelete */) return true;

		// An empty part tells the receiver that it has everything.
		String part = transfer.unsent[:min(transfer.unsent.len, _max_property_size())];
		xChangeProperty(ctx.display, transfer.requestor, transfer.property, transfer.target, 8, 0, part, part.len);
		xFlush(ctx.display);
		transfer.unsent = transfer.unsent[part.len..];
		transfer.last_progress = clock::now();
		if (!part) _end_transfer(idx);
		return true;
	}
	return false;
}

fn void _end_transfer(sz idx) @local
{
	X11SelectionTransfer transfer = ctx.selection_transfers[idx];
	free(transfer.text);
	ctx.selection_transfers.remove_at(idx);
	foreach (&other : ctx.selection_transfers)
	{
		if (other.requestor == transfer.requestor) return;
	}
	xSelectInput(ctx.display, transfer.requestor, 0);
}

fn int _handle_clipboard_selection_helper() @local
{
	XEvent event;
	xPending(ctx.display);
	if (xQLength(ctx.display) != 0 || xEventsQueued(ctx.display, 0) + xEventsQueued(ctx.display, 1) != 0)
	{
		xNextEvent(ctx.display, &event);
	}
	else
	{
		return 0;
	}

	if (event.type == 30) { _handle_clipboard_selection(&event); return 0; } // SelectionRequest
	return 0;
}

fn GfxFormat _image_get_format(void* image_ptr) @local
{
	// XImage*: bits_per_pixel/red_mask/green_mask/blue_mask live at a fixed
	// offset in the real struct; here we only ever set the format ourselves
	// right after xCreateImage, so this mirrors the original's fallback path.
	return BGRA8;
}

// --- wgpu

struct WgpuSurfaceSourceXlibWindow
{
	WgpuChainedStruct chain;
	XDisplay* display;
	XWindow window;
}

// --- Vulkan

struct VkXlibSurfaceCreateInfoKHR
{
	int sType;
	void* pNext;
	uint flags;
	XDisplay* dpy;
	XWindow window;
}


alias VkGetPhysicalDeviceXlibPresentationSupportKHRProc = fn uint(VkPhysicalDevice, uint, XDisplay*, VisualID);

// --- GLX

alias GlxCreateContextAttribsARBProc = fn GLXContext(XDisplay*, GLXFBConfig, GLXContext, int, int*);
alias GlxQueryExtensionsStringProc = fn ZString(XDisplay*, int);
alias GlxChooseVisualProc = fn XVisualInfo*(XDisplay*, int, int*);
alias GlxCreateContextProc = fn GLXContext(XDisplay*, XVisualInfo*, GLXContext, int);
alias GlxMakeCurrentProc = fn int(XDisplay*, GLXDrawable, GLXContext);
alias GlxGetCurrentContextProc = fn GLXContext();
alias GlxSwapBuffersProc = fn void(XDisplay*, GLXDrawable);
alias GlxSwapIntervalEXTProc = fn void(XDisplay*, GLXDrawable, int);
alias GlxGetVisualFromFBConfigProc = fn XVisualInfo*(XDisplay*, GLXFBConfig);
alias GlxGetFBConfigAttribProc = fn int(XDisplay*, GLXFBConfig, int, int*);
alias GlxGetProcAddressARBProc = fn void*(ZString);
alias GlxChooseFBConfigProc = fn GLXFBConfig*(XDisplay*, int, int*, int*);
alias GlxDestroyContextProc = fn void(XDisplay*, GLXContext);
alias GlxCreateWindowProc = fn GLXWindow(XDisplay*, GLXFBConfig, XWindow, int*);
alias GlxDestroyWindowProc = fn void(XDisplay*, GLXWindow);
alias GlxSwapIntervalNativeProc = fn int(int);

GlxCreateContextAttribsARBProc _glx_create_context_attribs_arb_fn;
GlxQueryExtensionsStringProc _glx_query_extensions_string_fn;
GlxChooseVisualProc _glx_choose_visual_fn;
GlxCreateContextProc _glx_create_context_fn;
GlxMakeCurrentProc _glx_make_current_fn;
GlxGetCurrentContextProc _glx_get_current_context_fn;
GlxSwapBuffersProc _glx_swap_buffers_fn;
GlxSwapIntervalEXTProc _glx_swap_interval_ext_fn;
GlxGetVisualFromFBConfigProc _glx_get_visual_from_fb_config_fn;
GlxGetFBConfigAttribProc _glx_get_fb_config_attrib_fn;
GlxGetProcAddressARBProc _glx_get_proc_address_arb_fn;
GlxChooseFBConfigProc _glx_choose_fb_config_fn;
GlxDestroyContextProc _glx_destroy_context_fn;
GlxCreateWindowProc _glx_create_window_fn;
GlxDestroyWindowProc _glx_destroy_window_fn;
GlxSwapIntervalNativeProc _glx_swap_interval_mesa_fn;
GlxSwapIntervalNativeProc _glx_swap_interval_sgi_fn;


macro void xi_set_mask(char* mask, int event)
{
	mask[event / 8] |= (char)(1 << (event % 8));
}

macro bool xi_mask_is_set(char* mask, int event) => (mask[event / 8] & (char)(1 << (event % 8))) != 0;

const KeySym XK_BACK_SPACE = 0xff08; const KeySym XK_TAB = 0xff09; const KeySym XK_RETURN = 0xff0d;
const KeySym XK_ESCAPE = 0xff1b; const KeySym XK_DELETE = 0xffff;
const KeySym XK_F1 = 0xffbe; const KeySym XK_F2 = 0xffbf; const KeySym XK_F3 = 0xffc0; const KeySym XK_F4 = 0xffc1;
const KeySym XK_F5 = 0xffc2; const KeySym XK_F6 = 0xffc3; const KeySym XK_F7 = 0xffc4; const KeySym XK_F8 = 0xffc5;
const KeySym XK_F9 = 0xffc6; const KeySym XK_F10 = 0xffc7; const KeySym XK_F11 = 0xffc8; const KeySym XK_F12 = 0xffc9;
const KeySym XK_F13 = 0xffca; const KeySym XK_F14 = 0xffcb; const KeySym XK_F15 = 0xffcc; const KeySym XK_F16 = 0xffcd;
const KeySym XK_F17 = 0xffce; const KeySym XK_F18 = 0xffcf; const KeySym XK_F19 = 0xffd0; const KeySym XK_F20 = 0xffd1;
const KeySym XK_F21 = 0xffd2; const KeySym XK_F22 = 0xffd3; const KeySym XK_F23 = 0xffd4; const KeySym XK_F24 = 0xffd5;
const KeySym XK_F25 = 0xffd6;
const KeySym XK_SHIFT_L = 0xffe1; const KeySym XK_SHIFT_R = 0xffe2;
const KeySym XK_CONTROL_L = 0xffe3; const KeySym XK_CONTROL_R = 0xffe4;
const KeySym XK_ALT_L = 0xffe9; const KeySym XK_ALT_R = 0xffea;
const KeySym XK_SUPER_L = 0xffeb; const KeySym XK_SUPER_R = 0xffec;
const KeySym XK_CAPS_LOCK = 0xffe5; const KeySym XK_NUM_LOCK = 0xff7f; const KeySym XK_SCROLL_LOCK = 0xff14;
const KeySym XK_UP = 0xff52; const KeySym XK_DOWN = 0xff54; const KeySym XK_LEFT = 0xff51; const KeySym XK_RIGHT = 0xff53;
const KeySym XK_HOME = 0xff50; const KeySym XK_END = 0xff57;
const KeySym XK_PAGE_UP = 0xff55; const KeySym XK_PAGE_DOWN = 0xff56;
const KeySym XK_INSERT = 0xff63; const KeySym XK_MENU = 0xff67;
const KeySym XK_KP_ADD = 0xffab; const KeySym XK_KP_SUBTRACT = 0xffad;
const KeySym XK_KP_MULTIPLY = 0xffaa; const KeySym XK_KP_DIVIDE = 0xffaf; const KeySym XK_KP_EQUAL = 0xffbd;
const KeySym XK_KP_ENTER = 0xff8d; const KeySym XK_KP_DECIMAL = 0xffae;
const KeySym XK_KP_0 = 0xffb0; const KeySym XK_KP_1 = 0xffb1; const KeySym XK_KP_2 = 0xffb2; const KeySym XK_KP_3 = 0xffb3;
const KeySym XK_KP_4 = 0xffb4; const KeySym XK_KP_5 = 0xffb5; const KeySym XK_KP_6 = 0xffb6; const KeySym XK_KP_7 = 0xffb7;
const KeySym XK_KP_8 = 0xffb8; const KeySym XK_KP_9 = 0xffb9;
const KeySym XK_PRINT = 0xff61; const KeySym XK_PAUSE = 0xff13;
