module std::gfx::wl @feat(WAYLAND_ENABLED) @link("wayland-client", "wayland-cursor", "wayland-egl", "xkbcommon") @private;

const uint WL_MARSHAL_FLAG_DESTROY = 1;
const uint WL_SEAT_CAPABILITY_POINTER = 1;
const uint WL_SEAT_CAPABILITY_KEYBOARD = 2;
const uint WL_POINTER_AXIS_VERTICAL_SCROLL = 0;
const uint WL_POINTER_AXIS_HORIZONTAL_SCROLL = 1;
const uint WL_OUTPUT_MODE_CURRENT = 1;
const uint WL_SHM_FORMAT_ARGB8888 = 0;

const uint ZXDG_TOPLEVEL_DECORATION_V1_MODE_CLIENT_SIDE = 1;
const uint ZXDG_TOPLEVEL_DECORATION_V1_MODE_SERVER_SIDE = 2;
const uint ZWP_POINTER_CONSTRAINTS_V1_LIFETIME_PERSISTENT = 2;

typedef WlDisplay = void;
typedef WlProxy = void;
typedef WlFixed = int;

macro WlFixed wlfixed_from_int(int i) => (WlFixed)(i * 256);
macro int WlFixed.to_int(self) => self / 256;
macro double WlFixed.to_double(self) => (double)self / 256.0;
macro WlFixed wlfixed_from_double(double d) => (WlFixed)(d * 256.0);

struct WlCallbackListener
{
	void* done; // fn void(void* data, WlProxy* callback, uint callback_data)
}

struct WlRegistryListener
{
	void* global;
	void* global_remove;
}
struct WlSeatListener
{
	void* capabilities;
	void* name;
}
struct WlShmListener
{
	void* format;
}
struct WlPointerListener
{
	void* enter;
	void* leave;
	void* motion;
	void* button;
	void* axis;
	void* frame;
	void* axis_source;
	void* axis_stop;
	void* axis_discrete;
}

struct WlKeyboardListener
{
	void* keymap;
	void* enter;
	void* leave;
	void* key;
	void* modifiers;
	void* repeat_info;
}

struct WlOutputListener
{
	void* geometry;
	void* mode;
	void* done;
	void* scale;
	void* name;
	void* description;
}

struct WlMessage
{
	ZString name;
	ZString signature;
	void* types;
}
struct WlInterface
{
	ZString name;
	int version;
	int method_count;
	WlMessage* methods;
	int event_count;
	WlMessage* events;
}
struct WlArray
{
	sz size;
	sz alloc;
	void* data;
}

typedef WlCursorTheme = void;
struct WlCursorImage
{
	uint width;
	uint height;
	uint hotspot_x;
	uint hotspot_y;
	uint delay;
}
struct WlCursor
{
	uint image_count;
	WlCursorImage** images;
	ZString name;
}

struct WlSurfaceListener
{
	void* enter;
	void* leave;
	void* preferred_buffer_scale;
	void* preferred_buffer_transform;
}
struct WlDataSourceListener
{
	void* target;
	void* send;
	void* cancelled;
	void* dnd_drop_performed;
	void* dnd_finished;
	void* action;
}
struct WlDataOfferListener
{
	void* offer;
	void* source_actions;
	void* action;
}
struct WlDataDeviceListener
{
	void* data_offer;
	void* enter;
	void* leave;
	void* motion;
	void* drop;
	void* selection;
}
struct XdgWmBaseListener
{
	void* ping;
}
struct XdgSurfaceListener
{
	void* configure;
}
struct XdgToplevelListener
{
	void* configure;
	void* close;
	void* configure_bounds;
	void* wm_capabilities;
}
struct ZxdgToplevelDecorationV1Listener
{
	void* configure;
}
struct ZwpRelativePointerV1Listener
{
	void* relative_motion;
}
struct ZwpLockedPointerV1Listener
{
	void* locked;
	void* unlocked;
}
struct ZxdgOutputV1Listener
{
	void* logical_position;
	void* logical_size;
	void* done;
	void* name;
	void* description;
}

typedef WlEglWindow = void;

// ==== thin wl_proxy_marshal_flags wrappers (normally wayland-scanner "static inline") ====
fn WlProxy* wl_display_sync(WlDisplay* display) => wl_proxy_marshal_flags((WlProxy*)display, 0, &wlCallbackInterface, wl_proxy_get_version((WlProxy*)display), 0, null);
fn int wl_callback_add_listener(WlProxy* callback, WlCallbackListener* listener, void* data) => wl_proxy_add_listener(callback, listener, data);
fn void wl_callback_destroy(WlProxy* callback) => wl_proxy_destroy(callback);
fn WlProxy* wl_display_get_registry(WlDisplay* display) => wl_proxy_marshal_flags((WlProxy*)display, 1, &wlRegistryInterface, wl_proxy_get_version((WlProxy*)display), 0, null);
fn void* wl_registry_bind(WlProxy* registry, uint name, WlInterface* iface, uint version) => (void*)wl_proxy_marshal_flags(registry, 0, iface, version, 0, name, iface.name, version, null);
fn int wl_registry_add_listener(WlProxy* registry, WlRegistryListener* listener, void* data) => wl_proxy_add_listener(registry, listener, data);
fn void wl_registry_destroy(WlProxy* registry) => wl_proxy_destroy(registry);

fn WlProxy* wl_compositor_create_surface(WlProxy* compositor) => wl_proxy_marshal_flags(compositor, 0, &wlSurfaceInterface, wl_proxy_get_version(compositor), 0, null);
fn WlProxy* wl_compositor_create_region(WlProxy* compositor) => wl_proxy_marshal_flags(compositor, 1, &wlRegionInterface, wl_proxy_get_version(compositor), 0, null);
fn void wl_compositor_destroy(WlProxy* compositor) => wl_proxy_destroy(compositor);

fn void wl_region_add(WlProxy* region, int x, int y, int w, int h) => wl_proxy_marshal_flags(region, 1, null, wl_proxy_get_version(region), 0, x, y, w, h);
fn void wl_region_destroy(WlProxy* region) => wl_proxy_marshal_flags(region, 0, null, wl_proxy_get_version(region), WL_MARSHAL_FLAG_DESTROY); 

fn int wl_surface_add_listener(WlProxy* surface, WlSurfaceListener* listener, void* data) => wl_proxy_add_listener(surface, listener, data);
fn void wl_surface_attach(WlProxy* surface, WlProxy* buffer, int x, int y) => wl_proxy_marshal_flags(surface, 1, null, wl_proxy_get_version(surface), 0, buffer, x, y);
fn void wl_surface_damage(WlProxy* surface, int x, int y, int w, int h) => wl_proxy_marshal_flags(surface, 2, null, wl_proxy_get_version(surface), 0, x, y, w, h);
fn void wl_surface_commit(WlProxy* surface) => wl_proxy_marshal_flags(surface, 6, null, wl_proxy_get_version(surface), 0);
fn void wl_surface_set_opaque_region(WlProxy* surface, WlProxy* region) => wl_proxy_marshal_flags(surface, 4, null, wl_proxy_get_version(surface), 0, region);
fn void wl_surface_destroy(WlProxy* surface) => wl_proxy_marshal_flags(surface, 0, null, wl_proxy_get_version(surface), WL_MARSHAL_FLAG_DESTROY);
fn void* wl_surface_get_user_data(WlProxy* surface) => wl_proxy_get_user_data(surface);
fn void wl_surface_set_user_data(WlProxy* surface, void* data) => wl_proxy_set_user_data(surface, data);

fn WlProxy* wl_seat_get_pointer(WlProxy* seat) => wl_proxy_marshal_flags(seat, 0, &wlPointerInterface, wl_proxy_get_version(seat), 0, null);
fn WlProxy* wl_seat_get_keyboard(WlProxy* seat) => wl_proxy_marshal_flags(seat, 1, &wlKeyboardInterface, wl_proxy_get_version(seat), 0, null);
fn int wl_seat_add_listener(WlProxy* seat, WlSeatListener* listener, void* data) => wl_proxy_add_listener(seat, listener, data);
fn void wl_seat_destroy(WlProxy* seat) => wl_proxy_destroy(seat);

fn int wl_pointer_add_listener(WlProxy* pointer, WlPointerListener* listener, void* data) => wl_proxy_add_listener(pointer, listener, data);
fn void wl_pointer_set_cursor(WlProxy* pointer, uint serial, WlProxy* surface, int hotspot_x, int hotspot_y) => wl_proxy_marshal_flags(pointer, 0, null, wl_proxy_get_version(pointer), 0, serial, surface, hotspot_x, hotspot_y);
fn void wl_pointer_release(WlProxy* pointer) => wl_proxy_marshal_flags(pointer, 1, null, wl_proxy_get_version(pointer), WL_MARSHAL_FLAG_DESTROY);

fn int wl_keyboard_add_listener(WlProxy* keyboard, WlKeyboardListener* listener, void* data) => wl_proxy_add_listener(keyboard, listener, data);
fn void wl_keyboard_release(WlProxy* keyboard) => wl_proxy_marshal_flags(keyboard, 0, null, wl_proxy_get_version(keyboard), WL_MARSHAL_FLAG_DESTROY);

fn int wl_output_add_listener(WlProxy* output, WlOutputListener* listener, void* data) => wl_proxy_add_listener(output, listener, data);
fn void* wl_output_get_user_data(WlProxy* output) => wl_proxy_get_user_data(output);
fn void wl_output_set_user_data(WlProxy* output, void* data) => wl_proxy_set_user_data(output, data);
fn void wl_output_release(WlProxy* output) => wl_proxy_marshal_flags(output, 0, null, wl_proxy_get_version(output), WL_MARSHAL_FLAG_DESTROY);

fn int wl_shm_add_listener(WlProxy* shm, WlShmListener* listener, void* data) => wl_proxy_add_listener(shm, listener, data);
fn WlProxy* wl_shm_create_pool(WlProxy* shm, int fd, int size) => wl_proxy_marshal_flags(shm, 0, &wlShmPoolInterface, wl_proxy_get_version(shm), 0, null, fd, size);
fn void wl_shm_destroy(WlProxy* shm) => wl_proxy_destroy(shm);

fn WlProxy* wl_shm_pool_create_buffer(WlProxy* pool, int offset, int w, int h, int stride, uint format) => wl_proxy_marshal_flags(pool, 0, &wlBufferInterface, wl_proxy_get_version(pool), 0, null, offset, w, h, stride, format);
fn void wl_shm_pool_destroy(WlProxy* pool) => wl_proxy_marshal_flags(pool, 1, null, wl_proxy_get_version(pool), WL_MARSHAL_FLAG_DESTROY);

fn void wl_buffer_destroy(WlProxy* buffer) => wl_proxy_marshal_flags(buffer, 0, null, wl_proxy_get_version(buffer), WL_MARSHAL_FLAG_DESTROY);

fn WlProxy* wl_data_device_manager_create_data_source(WlProxy* mgr) => wl_proxy_marshal_flags(mgr, 0, &wlDataSourceInterface, wl_proxy_get_version(mgr), 0, null);
fn WlProxy* wl_data_device_manager_get_data_device(WlProxy* mgr, WlProxy* seat) => wl_proxy_marshal_flags(mgr, 1, &wlDataDeviceInterface, wl_proxy_get_version(mgr), 0, null, seat);
fn void wl_data_device_manager_release(WlProxy* mgr) => wl_proxy_marshal_flags(mgr, 2, null, wl_proxy_get_version(mgr), WL_MARSHAL_FLAG_DESTROY);
fn void wl_data_device_manager_destroy(WlProxy* mgr) => wl_proxy_destroy(mgr);

fn void wl_data_source_offer(WlProxy* source, ZString mime_type) => wl_proxy_marshal_flags(source, 0, null, wl_proxy_get_version(source), 0, mime_type);
fn int wl_data_source_add_listener(WlProxy* source, WlDataSourceListener* listener, void* data) => wl_proxy_add_listener(source, listener, data);
fn void wl_data_source_destroy(WlProxy* source) => wl_proxy_marshal_flags(source, 1, null, wl_proxy_get_version(source), WL_MARSHAL_FLAG_DESTROY);

fn int wl_data_offer_add_listener(WlProxy* offer, WlDataOfferListener* listener, void* data) => wl_proxy_add_listener(offer, listener, data);
fn void wl_data_offer_accept(WlProxy* offer, uint serial, ZString mime_type) => wl_proxy_marshal_flags(offer, 0, null, wl_proxy_get_version(offer), 0, serial, mime_type);
fn void wl_data_offer_receive(WlProxy* offer, ZString mime_type, int fd) => wl_proxy_marshal_flags(offer, 1, null, wl_proxy_get_version(offer), 0, mime_type, fd);
fn void wl_data_offer_destroy(WlProxy* offer) => wl_proxy_marshal_flags(offer, 2, null, wl_proxy_get_version(offer), WL_MARSHAL_FLAG_DESTROY);
fn void wl_data_offer_finish(WlProxy* offer) => wl_proxy_marshal_flags(offer, 3, null, wl_proxy_get_version(offer), 0);
fn void wl_data_offer_set_actions(WlProxy* offer, uint dnd_actions, uint preferred_action) => wl_proxy_marshal_flags(offer, 4, null, wl_proxy_get_version(offer), 0, dnd_actions, preferred_action);

fn int wl_data_device_add_listener(WlProxy* dev, WlDataDeviceListener* listener, void* data) => wl_proxy_add_listener(dev, listener, data);
fn void wl_data_device_set_selection(WlProxy* dev, WlProxy* source, uint serial) => wl_proxy_marshal_flags(dev, 1, null, wl_proxy_get_version(dev), 0, source, serial);
fn void wl_data_device_release(WlProxy* dev) => wl_proxy_marshal_flags(dev, 2, null, wl_proxy_get_version(dev), WL_MARSHAL_FLAG_DESTROY);
fn void wl_data_device_destroy(WlProxy* dev) => wl_proxy_destroy(dev);

extern fn WlDisplay* wl_display_connect(ZString name);
extern fn void wl_display_disconnect(WlDisplay* display);
extern fn int wl_display_get_fd(WlDisplay* display);
extern fn int wl_display_dispatch(WlDisplay* display);
extern fn int wl_display_dispatch_pending(WlDisplay* display);
extern fn int wl_display_flush(WlDisplay* display);
extern fn int wl_display_roundtrip(WlDisplay* display);
extern fn int wl_display_prepare_read(WlDisplay* display);
extern fn int wl_display_read_events(WlDisplay* display);
extern fn void wl_display_cancel_read(WlDisplay* display);
extern fn int wl_display_get_error(WlDisplay* display);
extern fn WlProxy* wl_proxy_marshal_flags(WlProxy* proxy, uint opcode, WlInterface* iface, uint version, uint flags, ...);
extern fn int wl_proxy_add_listener(WlProxy* proxy, void* implementation, void* data);
extern fn void* wl_proxy_get_user_data(WlProxy* proxy);
extern fn void wl_proxy_set_user_data(WlProxy* proxy, void* data);
extern fn uint wl_proxy_get_version(WlProxy* proxy);
extern fn void wl_proxy_destroy(WlProxy* proxy);
extern fn void wl_proxy_marshal(WlProxy* proxy, uint opcode, ...);

extern WlInterface wlCallbackInterface @cname("wl_callback_interface");
extern WlInterface wlRegistryInterface @cname("wl_registry_interface");
extern WlInterface wlCompositorInterface @cname("wl_compositor_interface");
extern WlInterface wlSurfaceInterface @cname("wl_surface_interface");
extern WlInterface wlSeatInterface @cname("wl_seat_interface");
extern WlInterface wlPointerInterface @cname("wl_pointer_interface");
extern WlInterface wlKeyboardInterface @cname("wl_keyboard_interface");
extern WlInterface wlOutputInterface @cname("wl_output_interface");
extern WlInterface wlShmInterface @cname("wl_shm_interface");
extern WlInterface wlShmPoolInterface @cname("wl_shm_pool_interface");
extern WlInterface wlBufferInterface @cname("wl_buffer_interface");
extern WlInterface wlRegionInterface @cname("wl_region_interface");
extern WlInterface wlDataDeviceManagerInterface @cname("wl_data_device_manager_interface");
extern WlInterface wlDataDeviceInterface @cname("wl_data_device_interface");
extern WlInterface wlDataSourceInterface @cname("wl_data_source_interface");
extern WlInterface wlDataOfferInterface @cname("wl_data_offer_interface");

// ---- xdg-toplevel-icon-v1 ----
fn void xdg_toplevel_icon_manager_v1_set_icon(WlProxy* mgr, WlProxy* toplevel, WlProxy* icon) => wl_proxy_marshal_flags(mgr, 2, null, wl_proxy_get_version(mgr), 0, toplevel, icon);
fn WlProxy* xdg_toplevel_icon_manager_v1_create_icon(WlProxy* mgr) => wl_proxy_marshal_flags(mgr, 1, &xdgToplevelIconV1Interface, wl_proxy_get_version(mgr), 0, null);
fn void xdg_toplevel_icon_manager_v1_destroy(WlProxy* mgr) => wl_proxy_marshal_flags(mgr, 0, null, wl_proxy_get_version(mgr), WL_MARSHAL_FLAG_DESTROY);
fn void xdg_toplevel_icon_v1_add_buffer(WlProxy* icon, WlProxy* buffer, int scale) => wl_proxy_marshal_flags(icon, 2, null, wl_proxy_get_version(icon), 0, buffer, scale);
fn void xdg_toplevel_icon_v1_destroy(WlProxy* icon) => wl_proxy_marshal_flags(icon, 0, null, wl_proxy_get_version(icon), WL_MARSHAL_FLAG_DESTROY);

// ---- xdg-output-unstable-v1 ----
fn WlProxy* zxdg_output_manager_v1_get_xdg_output(WlProxy* mgr, WlProxy* output) => wl_proxy_marshal_flags(mgr, 1, &zxdgOutputV1Interface, wl_proxy_get_version(mgr), 0, null, output);
fn void zxdg_output_manager_v1_destroy(WlProxy* mgr) => wl_proxy_marshal_flags(mgr, 0, null, wl_proxy_get_version(mgr), WL_MARSHAL_FLAG_DESTROY);
fn void zxdg_output_v1_add_listener(WlProxy* out, ZxdgOutputV1Listener* listener, void* data) => wl_proxy_add_listener(out, listener, data);
fn void zxdg_output_v1_destroy(WlProxy* out) => wl_proxy_marshal_flags(out, 0, null, wl_proxy_get_version(out), WL_MARSHAL_FLAG_DESTROY);

// ---- pointer-warp-v1 ----
fn void wp_pointer_warp_v1_warp_pointer(WlProxy* warp, WlProxy* surface, WlProxy* pointer, WlFixed x, WlFixed y, uint serial) => wl_proxy_marshal_flags(warp, 1, null, wl_proxy_get_version(warp), 0, surface, pointer, x, y, serial);
fn void wp_pointer_warp_v1_destroy(WlProxy* warp) => wl_proxy_marshal_flags(warp, 0, null, wl_proxy_get_version(warp), WL_MARSHAL_FLAG_DESTROY);

// ---- libwayland-egl ----
extern fn WlEglWindow* wl_egl_window_create(WlProxy* surface, int width, int height);
extern fn void wl_egl_window_destroy(WlEglWindow* window);
extern fn void wl_egl_window_resize(WlEglWindow* window, int width, int height, int dx, int dy);

// ---- libwayland-cursor ----
extern fn WlCursorTheme* wl_cursor_theme_load(ZString name, int size, void* shm);
extern fn void wl_cursor_theme_destroy(WlCursorTheme* theme);
extern fn WlCursor* wl_cursor_theme_get_cursor(WlCursorTheme* theme, ZString name);
extern fn WlProxy* wl_cursor_image_get_buffer(WlCursorImage* image);

// ---- libxkbcommon ----
typedef XkbContext = void;
typedef XkbKeymap = void;
typedef XkbState = void;
typedef XkbComposeTable = void;
typedef XkbComposeState = void;
alias XkbKeysym = uint;
alias XkbKeycode = uint;
extern fn XkbContext* xkb_context_new(int flags);
extern fn void xkb_context_unref(XkbContext* ctx);
extern fn XkbKeymap* xkb_keymap_new_from_string(XkbContext* ctx, ZString string, int format, int flags);
extern fn void xkb_keymap_unref(XkbKeymap* keymap);
extern fn int xkb_state_mod_name_is_active(XkbState* state, ZString name, int type);
extern fn int xkb_state_led_name_is_active(XkbState* state, ZString name);
extern fn XkbState* xkb_state_new(XkbKeymap* keymap);
extern fn void xkb_state_unref(XkbState* state);
extern fn uint xkb_state_update_mask(XkbState* state, uint depressed, uint latched, uint locked, uint depressed_layout, uint latched_layout, uint locked_layout);
extern fn int xkb_state_key_get_syms(XkbState* state, XkbKeycode key, XkbKeysym** syms);
extern fn XkbKeysym xkb_state_key_get_one_sym(XkbState* state, XkbKeycode key);
extern fn uint xkb_state_key_get_layout(XkbState* state, XkbKeycode key);
extern fn int xkb_keymap_key_get_syms_by_level(XkbKeymap* keymap, XkbKeycode key, uint layout, uint level, XkbKeysym** syms);
extern fn uint xkb_keysym_to_utf32(XkbKeysym sym);
extern fn XkbComposeTable* xkb_compose_table_new_from_locale(XkbContext* ctx, ZString locale, int flags);
extern fn void xkb_compose_table_unref(XkbComposeTable* table);
extern fn XkbComposeState* xkb_compose_state_new(XkbComposeTable* table, int flags);
extern fn void xkb_compose_state_unref(XkbComposeState* state);
extern fn int xkb_compose_state_feed(XkbComposeState* state, XkbKeysym sym);
extern fn int xkb_compose_state_get_status(XkbComposeState* state);
extern fn XkbKeysym xkb_compose_state_get_one_sym(XkbComposeState* state);

// ---- pointer-constraints-unstable-v1 ----
fn WlProxy* zwp_pointer_constraints_v1_lock_pointer(WlProxy* mgr, WlProxy* surface, WlProxy* pointer, WlProxy* region, uint lifetime) => wl_proxy_marshal_flags(mgr, 1, &zwpLockedPointerV1Interface, wl_proxy_get_version(mgr), 0, null, surface, pointer, region, lifetime);
fn void zwp_pointer_constraints_v1_destroy(WlProxy* mgr) => wl_proxy_marshal_flags(mgr, 0, null, wl_proxy_get_version(mgr), WL_MARSHAL_FLAG_DESTROY);
fn void zwp_locked_pointer_v1_add_listener(WlProxy* lp, ZwpLockedPointerV1Listener* listener, void* data) => wl_proxy_add_listener(lp, listener, data);
fn void zwp_locked_pointer_v1_destroy(WlProxy* lp) => wl_proxy_marshal_flags(lp, 0, null, wl_proxy_get_version(lp), WL_MARSHAL_FLAG_DESTROY);

// ---- relative-pointer-unstable-v1 ----
fn WlProxy* zwp_relative_pointer_manager_v1_get_relative_pointer(WlProxy* mgr, WlProxy* pointer) => wl_proxy_marshal_flags(mgr, 1, &zwpRelativePointerV1Interface, wl_proxy_get_version(mgr), 0, null, pointer);
fn void zwp_relative_pointer_manager_v1_destroy(WlProxy* mgr) => wl_proxy_marshal_flags(mgr, 0, null, wl_proxy_get_version(mgr), WL_MARSHAL_FLAG_DESTROY);
fn void zwp_relative_pointer_v1_add_listener(WlProxy* rel, ZwpRelativePointerV1Listener* listener, void* data) => wl_proxy_add_listener(rel, listener, data);
fn void zwp_relative_pointer_v1_destroy(WlProxy* rel) => wl_proxy_marshal_flags(rel, 0, null, wl_proxy_get_version(rel), WL_MARSHAL_FLAG_DESTROY);

// ---- wlr-layer-shell-unstable-v1 ----
struct ZwlrLayerSurfaceV1Listener
{
	void* configure;
	void* closed;
}

fn WlProxy* zwlr_layer_shell_v1_get_layer_surface(WlProxy* shell, WlProxy* surface, WlProxy* output, uint layer, ZString namespace) =>
	wl_proxy_marshal_flags(shell, 0, &zwlrLayerSurfaceV1Interface, wl_proxy_get_version(shell), 0, null, surface, output, layer, namespace);
fn void zwlr_layer_shell_v1_destroy(WlProxy* shell) =>
	wl_proxy_marshal_flags(shell, 1, null, wl_proxy_get_version(shell), WL_MARSHAL_FLAG_DESTROY);

fn void zwlr_layer_surface_v1_add_listener(WlProxy* ls, ZwlrLayerSurfaceV1Listener* listener, void* data) =>
	wl_proxy_add_listener(ls, listener, data);
fn void zwlr_layer_surface_v1_set_size(WlProxy* ls, uint width, uint height) =>
	wl_proxy_marshal_flags(ls, 0, null, wl_proxy_get_version(ls), 0, width, height);
fn void zwlr_layer_surface_v1_set_anchor(WlProxy* ls, uint anchor) =>
	wl_proxy_marshal_flags(ls, 1, null, wl_proxy_get_version(ls), 0, anchor);
fn void zwlr_layer_surface_v1_set_exclusive_zone(WlProxy* ls, int zone) =>
	wl_proxy_marshal_flags(ls, 2, null, wl_proxy_get_version(ls), 0, zone);
fn void zwlr_layer_surface_v1_set_margin(WlProxy* ls, int top, int right, int bottom, int left) =>
	wl_proxy_marshal_flags(ls, 3, null, wl_proxy_get_version(ls), 0, top, right, bottom, left);
fn void zwlr_layer_surface_v1_set_keyboard_interactivity(WlProxy* ls, uint interactivity) =>
	wl_proxy_marshal_flags(ls, 4, null, wl_proxy_get_version(ls), 0, interactivity);
fn void zwlr_layer_surface_v1_ack_configure(WlProxy* ls, uint serial) =>
	wl_proxy_marshal_flags(ls, 6, null, wl_proxy_get_version(ls), 0, serial);
fn void zwlr_layer_surface_v1_destroy(WlProxy* ls) =>
	wl_proxy_marshal_flags(ls, 7, null, wl_proxy_get_version(ls), WL_MARSHAL_FLAG_DESTROY);
fn void zwlr_layer_surface_v1_set_layer(WlProxy* ls, uint layer) =>
	wl_proxy_marshal_flags(ls, 8, null, wl_proxy_get_version(ls), 0, layer);
fn void zwlr_layer_surface_v1_set_exclusive_edge(WlProxy* ls, uint edge) =>
	wl_proxy_marshal_flags(ls, 9, null, wl_proxy_get_version(ls), 0, edge);

// ---- xdg-decoration-unstable-v1 ----
fn WlProxy* zxdg_decoration_manager_v1_get_toplevel_decoration(WlProxy* mgr, WlProxy* toplevel) => wl_proxy_marshal_flags(mgr, 1, &zxdgToplevelDecorationV1Interface, wl_proxy_get_version(mgr), 0, null, toplevel);
fn void zxdg_decoration_manager_v1_destroy(WlProxy* mgr) => wl_proxy_marshal_flags(mgr, 0, null, wl_proxy_get_version(mgr), WL_MARSHAL_FLAG_DESTROY);
fn void zxdg_toplevel_decoration_v1_add_listener(WlProxy* dec, ZxdgToplevelDecorationV1Listener* listener, void* data) => wl_proxy_add_listener(dec, listener, data);
fn void zxdg_toplevel_decoration_v1_set_mode(WlProxy* dec, uint mode) => wl_proxy_marshal_flags(dec, 1, null, wl_proxy_get_version(dec), 0, mode);
fn void zxdg_toplevel_decoration_v1_destroy(WlProxy* dec) => wl_proxy_marshal_flags(dec, 0, null, wl_proxy_get_version(dec), WL_MARSHAL_FLAG_DESTROY);

// ---- xdg-shell (stable) ----
fn void xdg_wm_base_add_listener(WlProxy* base, XdgWmBaseListener* listener, void* data) => wl_proxy_add_listener(base, listener, data);
fn void xdg_wm_base_pong(WlProxy* base, uint serial) => wl_proxy_marshal_flags(base, 3, null, wl_proxy_get_version(base), 0, serial);
fn WlProxy* xdg_wm_base_get_xdg_surface(WlProxy* base, WlProxy* surface) => wl_proxy_marshal_flags(base, 2, &xdgSurfaceInterface, wl_proxy_get_version(base), 0, null, surface);
fn void xdg_wm_base_set_user_data(WlProxy* base, void* data) => wl_proxy_set_user_data(base, data);
fn void xdg_wm_base_destroy(WlProxy* base) => wl_proxy_marshal_flags(base, 0, null, wl_proxy_get_version(base), WL_MARSHAL_FLAG_DESTROY);

fn void xdg_surface_add_listener(WlProxy* surface, XdgSurfaceListener* listener, void* data) => wl_proxy_add_listener(surface, listener, data);
fn void xdg_surface_ack_configure(WlProxy* surface, uint serial) => wl_proxy_marshal_flags(surface, 4, null, wl_proxy_get_version(surface), 0, serial);
fn WlProxy* xdg_surface_get_toplevel(WlProxy* surface) => wl_proxy_marshal_flags(surface, 1, &xdgToplevelInterface, wl_proxy_get_version(surface), 0, null);
fn void xdg_surface_set_window_geometry(WlProxy* surface, int x, int y, int w, int h) => wl_proxy_marshal_flags(surface, 3, null, wl_proxy_get_version(surface), 0, x, y, w, h);
fn void xdg_surface_destroy(WlProxy* surface) => wl_proxy_marshal_flags(surface, 0, null, wl_proxy_get_version(surface), WL_MARSHAL_FLAG_DESTROY);

fn void xdg_toplevel_add_listener(WlProxy* toplevel, XdgToplevelListener* listener, void* data) => wl_proxy_add_listener(toplevel, listener, data);
fn void xdg_toplevel_set_title(WlProxy* toplevel, ZString title) => wl_proxy_marshal_flags(toplevel, 2, null, wl_proxy_get_version(toplevel), 0, title);
fn void xdg_toplevel_set_app_id(WlProxy* toplevel, ZString app_id) => wl_proxy_marshal_flags(toplevel, 3, null, wl_proxy_get_version(toplevel), 0, app_id);
fn void xdg_toplevel_set_max_size(WlProxy* toplevel, int w, int h) => wl_proxy_marshal_flags(toplevel, 7, null, wl_proxy_get_version(toplevel), 0, w, h);
fn void xdg_toplevel_set_min_size(WlProxy* toplevel, int w, int h) => wl_proxy_marshal_flags(toplevel, 8, null, wl_proxy_get_version(toplevel), 0, w, h);
fn void xdg_toplevel_set_maximized(WlProxy* toplevel) => wl_proxy_marshal_flags(toplevel, 9, null, wl_proxy_get_version(toplevel), 0);
fn void xdg_toplevel_unset_maximized(WlProxy* toplevel) => wl_proxy_marshal_flags(toplevel, 10, null, wl_proxy_get_version(toplevel), 0);
fn void xdg_toplevel_set_fullscreen(WlProxy* toplevel, WlProxy* output) => wl_proxy_marshal_flags(toplevel, 11, null, wl_proxy_get_version(toplevel), 0, output);
fn void xdg_toplevel_unset_fullscreen(WlProxy* toplevel) => wl_proxy_marshal_flags(toplevel, 12, null, wl_proxy_get_version(toplevel), 0);
fn void xdg_toplevel_set_minimized(WlProxy* toplevel) => wl_proxy_marshal_flags(toplevel, 13, null, wl_proxy_get_version(toplevel), 0);
fn void xdg_toplevel_destroy(WlProxy* toplevel) => wl_proxy_marshal_flags(toplevel, 0, null, wl_proxy_get_version(toplevel), WL_MARSHAL_FLAG_DESTROY);


// ---- libxkbcommon (keysyms and flags) ----
const int XKB_CONTEXT_NO_FLAGS = 0;
const int XKB_KEYMAP_FORMAT_TEXT_V1 = 1;
const int XKB_KEYMAP_COMPILE_NO_FLAGS = 0;
const int XKB_STATE_MODS_LOCKED = 1 << 2;
const int XKB_COMPOSE_COMPILE_NO_FLAGS = 0;
const int XKB_COMPOSE_STATE_NO_FLAGS = 0;
const int XKB_COMPOSE_FEED_IGNORED = 0;
const int XKB_COMPOSE_FEED_ACCEPTED = 1;
const int XKB_COMPOSE_NOTHING = 0;
const int XKB_COMPOSE_COMPOSING = 1;
const int XKB_COMPOSE_COMPOSED = 2;
const int XKB_COMPOSE_CANCELLED = 3;
const XkbKeysym XKB_KEY_NO_SYMBOL = 0;
const XkbKeysym XKB_KEY_BACK_SPACE = 0xff08;
const XkbKeysym XKB_KEY_TAB = 0xff09;
const XkbKeysym XKB_KEY_RETURN = 0xff0d;
const XkbKeysym XKB_KEY_ESCAPE = 0xff1b;
const XkbKeysym XKB_KEY_DELETE = 0xffff;
const XkbKeysym XKB_KEY_F1        = 0xffbe;
const XkbKeysym XKB_KEY_F2        = 0xffbf;
const XkbKeysym XKB_KEY_F3        = 0xffc0;
const XkbKeysym XKB_KEY_F4        = 0xffc1;
const XkbKeysym XKB_KEY_F5        = 0xffc2;
const XkbKeysym XKB_KEY_F6        = 0xffc3;
const XkbKeysym XKB_KEY_F7        = 0xffc4;
const XkbKeysym XKB_KEY_F8        = 0xffc5;
const XkbKeysym XKB_KEY_F9        = 0xffc6;
const XkbKeysym XKB_KEY_F10       = 0xffc7;
const XkbKeysym XKB_KEY_F11       = 0xffc8;
const XkbKeysym XKB_KEY_F12       = 0xffc9;
const XkbKeysym XKB_KEY_F13       = 0xffca;
const XkbKeysym XKB_KEY_F14       = 0xffcb;
const XkbKeysym XKB_KEY_F15       = 0xffcc;
const XkbKeysym XKB_KEY_F16       = 0xffcd;
const XkbKeysym XKB_KEY_F17       = 0xffce;
const XkbKeysym XKB_KEY_F18       = 0xffcf;
const XkbKeysym XKB_KEY_F19       = 0xffd0;
const XkbKeysym XKB_KEY_F20       = 0xffd1;
const XkbKeysym XKB_KEY_F21       = 0xffd2;
const XkbKeysym XKB_KEY_F22       = 0xffd3;
const XkbKeysym XKB_KEY_F23       = 0xffd4;
const XkbKeysym XKB_KEY_F24       = 0xffd5;
const XkbKeysym XKB_KEY_F25       = 0xffd6;
const XkbKeysym XKB_KEY_SHIFT_L   = 0xffe1;
const XkbKeysym XKB_KEY_SHIFT_R   = 0xffe2;
const XkbKeysym XKB_KEY_CONTROL_L = 0xffe3;
const XkbKeysym XKB_KEY_CONTROL_R = 0xffe4;
const XkbKeysym XKB_KEY_CAPS_LOCK = 0xffe5;
const XkbKeysym XKB_KEY_ALT_L     = 0xffe9;
const XkbKeysym XKB_KEY_ALT_R     = 0xffea;
const XkbKeysym XKB_KEY_SUPER_L   = 0xffeb;
const XkbKeysym XKB_KEY_SUPER_R   = 0xffec;
const XkbKeysym XKB_KEY_NUM_LOCK  = 0xff7f;
const XkbKeysym XKB_KEY_SCROLL_LOCK = 0xff14;
const XkbKeysym XKB_KEY_UP        = 0xff52;
const XkbKeysym XKB_KEY_DOWN      = 0xff54;
const XkbKeysym XKB_KEY_LEFT      = 0xff51;
const XkbKeysym XKB_KEY_RIGHT     = 0xff53;
const XkbKeysym XKB_KEY_HOME = 0xff50;
const XkbKeysym XKB_KEY_END = 0xff57;
const XkbKeysym XKB_KEY_PAGE_UP = 0xff55;
const XkbKeysym XKB_KEY_PAGE_DOWN = 0xff56;
const XkbKeysym XKB_KEY_INSERT = 0xff63;
const XkbKeysym XKB_KEY_MENU = 0xff67;
const XkbKeysym XKB_KEY_KP_ADD = 0xffab;
const XkbKeysym XKB_KEY_KP_SUBTRACT = 0xffad;
const XkbKeysym XKB_KEY_KP_MULTIPLY = 0xffaa;
const XkbKeysym XKB_KEY_KP_DIVIDE = 0xffaf;
const XkbKeysym XKB_KEY_KP_EQUAL = 0xffbd;
const XkbKeysym XKB_KEY_KP_ENTER = 0xff8d;
const XkbKeysym XKB_KEY_KP_DECIMAL = 0xffae;
const XkbKeysym XKB_KEY_KP_0 = 0xffb0;
const XkbKeysym XKB_KEY_KP_1 = 0xffb1;
const XkbKeysym XKB_KEY_KP_2 = 0xffb2;
const XkbKeysym XKB_KEY_KP_3 = 0xffb3;
const XkbKeysym XKB_KEY_KP_4 = 0xffb4;
const XkbKeysym XKB_KEY_KP_5 = 0xffb5;
const XkbKeysym XKB_KEY_KP_6 = 0xffb6;
const XkbKeysym XKB_KEY_KP_7 = 0xffb7;
const XkbKeysym XKB_KEY_KP_8 = 0xffb8;
const XkbKeysym XKB_KEY_KP_9 = 0xffb9;
const XkbKeysym XKB_KEY_PRINT = 0xff61;
const XkbKeysym XKB_KEY_PAUSE = 0xff13;

// Dummy types table to prevent libwayland-client from dereferencing NULL[i] on WAYLAND_DEBUG=1
void*[8] wl_untyped_args = {  };

WlMessage[4] xdg_wm_base_requests = {
	{ "destroy", "", null },
	{ "create_positioner", "n", &wl_untyped_args },
	{ "get_xdg_surface", "no", &wl_untyped_args },
	{ "pong", "u", null },
};
WlMessage[1] xdg_wm_base_events = {
	{ "ping", "u", null },
};
WlInterface xdgWmBaseInterface @weak @export("xdg_wm_base_interface") = {
	.name = "xdg_wm_base", .version = 7,
	.method_count = 4, .methods = &xdg_wm_base_requests,
	.event_count = 1, .events = &xdg_wm_base_events,
};

// xdg_surface
WlMessage[5] xdg_surface_requests = {
	{ "destroy", "", null },
	{ "get_toplevel", "n", &wl_untyped_args },
	{ "get_popup", "n?oo", &wl_untyped_args },
	{ "set_window_geometry", "iiii", null },
	{ "ack_configure", "u", null },
};
WlMessage[1] xdg_surface_events = {
	{ "configure", "u", null },
};
WlInterface xdgSurfaceInterface @weak @export("xdg_surface_interface") = {
	.name = "xdg_surface", .version = 7,
	.method_count = 5, .methods = &xdg_surface_requests[0],
	.event_count = 1, .events = &xdg_surface_events[0],
};

// xdg_toplevel
WlMessage[14] xdg_toplevel_requests = {
	{ "destroy", "", null },
	{ "set_parent", "?o", &wl_untyped_args },
	{ "set_title", "s", null },
	{ "set_app_id", "s", null },
	{ "show_window_menu", "ouii", &wl_untyped_args },
	{ "move", "ou", &wl_untyped_args },
	{ "resize", "ouu", &wl_untyped_args },
	{ "set_max_size", "ii", null },
	{ "set_min_size", "ii", null },
	{ "set_maximized", "", null },
	{ "unset_maximized", "", null },
	{ "set_fullscreen", "?o", &wl_untyped_args },
	{ "unset_fullscreen", "", null },
	{ "set_minimized", "", null },
};
WlMessage[4] xdg_toplevel_events = {
	{ "configure", "iia", null },
	{ "close", "", null },
	{ "configure_bounds", "4ii", null },
	{ "wm_capabilities", "5a", null },
};
WlInterface xdgToplevelInterface @weak @export("xdg_toplevel_interface") = {
	.name = "xdg_toplevel", .version = 7,
	.method_count = 14, .methods = &xdg_toplevel_requests[0],
	.event_count = 4, .events = &xdg_toplevel_events[0],
};

// zxdg_decoration_manager_v1
WlMessage[2] zxdg_decoration_manager_v1_requests = {
	{ "destroy", "", null },
	{ "get_toplevel_decoration", "no", &wl_untyped_args },
};
WlInterface zxdgDecorationManagerV1Interface @weak @export("zxdg_decoration_manager_v1_interface") = {
	.name = "zxdg_decoration_manager_v1", .version = 2,
	.method_count = 2, .methods = &zxdg_decoration_manager_v1_requests[0],
	.event_count = 0, .events = null,
};

WlMessage[3] zxdg_toplevel_decoration_v1_requests = {
	{ "destroy", "", null },
	{ "set_mode", "u", null },
	{ "unset_mode", "", null },
};
WlMessage[1] zxdg_toplevel_decoration_v1_events = {
	{ "configure", "u", null },
};
WlInterface zxdgToplevelDecorationV1Interface @weak @export("zxdg_toplevel_decoration_v1_interface") = {
	.name = "zxdg_toplevel_decoration_v1", .version = 2,
	.method_count = 3, .methods = &zxdg_toplevel_decoration_v1_requests[0],
	.event_count = 1, .events = &zxdg_toplevel_decoration_v1_events[0],
};

// zwp_pointer_constraints_v1
WlMessage[3] zwp_pointer_constraints_v1_requests = {
	{ "destroy", "", null },
	{ "lock_pointer", "noo?ou", &wl_untyped_args },
	{ "confine_pointer", "noo?ou", &wl_untyped_args },
};
WlInterface zwpPointerConstraintsV1Interface @weak @export("zwp_pointer_constraints_v1_interface") = {
	.name = "zwp_pointer_constraints_v1", .version = 1,
	.method_count = 3, .methods = &zwp_pointer_constraints_v1_requests[0],
	.event_count = 0, .events = null,
};

WlMessage[3] zwp_locked_pointer_v1_requests = {
	{ "destroy", "", null },
	{ "set_cursor_position_hint", "ff", null },
	{ "set_region", "?o", &wl_untyped_args },
};
WlMessage[2] zwp_locked_pointer_v1_events = {
	{ "locked", "", null },
	{ "unlocked", "", null },
};
WlInterface zwpLockedPointerV1Interface @weak @export("zwp_locked_pointer_v1_interface") = {
	.name = "zwp_locked_pointer_v1", .version = 1,
	.method_count = 3, .methods = &zwp_locked_pointer_v1_requests[0],
	.event_count = 2, .events = &zwp_locked_pointer_v1_events[0],
};

// zwp_relative_pointer_manager_v1
WlMessage[2] zwp_relative_pointer_manager_v1_requests = {
	{ "destroy", "", null },
	{ "get_relative_pointer", "no", &wl_untyped_args },
};
WlInterface zwpRelativePointerManagerV1Interface @weak @export("zwp_relative_pointer_manager_v1_interface") = {
	.name = "zwp_relative_pointer_manager_v1", .version = 1,
	.method_count = 2, .methods = &zwp_relative_pointer_manager_v1_requests[0],
	.event_count = 0, .events = null,
};

WlMessage[1] zwp_relative_pointer_v1_requests = {
	{ "destroy", "", null },
};
WlMessage[1] zwp_relative_pointer_v1_events = {
	{ "relative_motion", "uuffff", null },
};
WlInterface zwpRelativePointerV1Interface @weak @export("zwp_relative_pointer_v1_interface") = {
	.name = "zwp_relative_pointer_v1", .version = 1,
	.method_count = 1, .methods = &zwp_relative_pointer_v1_requests[0],
	.event_count = 1, .events = &zwp_relative_pointer_v1_events[0],
};

// zxdg_output_manager_v1
WlMessage[2] zxdg_output_manager_v1_requests = {
	{ "destroy", "", null },
	{ "get_xdg_output", "no", &wl_untyped_args },
};
WlInterface zxdgOutputManagerV1Interface @weak @export("zxdg_output_manager_v1_interface") = {
	.name = "zxdg_output_manager_v1", .version = 3,
	.method_count = 2, .methods = &zxdg_output_manager_v1_requests[0],
	.event_count = 0, .events = null,
};

WlMessage[1] zxdg_output_v1_requests = {
	{ "destroy", "", null },
};
WlMessage[5] zxdg_output_v1_events = {
	{ "logical_position", "ii", null },
	{ "logical_size", "ii", null },
	{ "done", "", null },
	{ "name", "2s", null },
	{ "description", "2s", null },
};
WlInterface zxdgOutputV1Interface @weak @export("zxdg_output_v1_interface") = {
	.name = "zxdg_output_v1", .version = 3,
	.method_count = 1, .methods = &zxdg_output_v1_requests[0],
	.event_count = 5, .events = &zxdg_output_v1_events[0],
};

// xdg_toplevel_icon_manager_v1
WlMessage[3] xdg_toplevel_icon_manager_v1_requests = {
	{ "destroy", "", null },
	{ "create_icon", "n", &wl_untyped_args },
	{ "set_icon", "o?o", &wl_untyped_args },
};
WlMessage[2] xdg_toplevel_icon_manager_v1_events = {
	{ "icon_size", "i", null },
	{ "done", "", null },
};
WlInterface xdgToplevelIconManagerV1Interface @weak @export("xdg_toplevel_icon_manager_v1_interface") = {
	.name = "xdg_toplevel_icon_manager_v1", .version = 1,
	.method_count = 3, .methods = &xdg_toplevel_icon_manager_v1_requests[0],
	.event_count = 2, .events = &xdg_toplevel_icon_manager_v1_events[0],
};

WlMessage[3] xdg_toplevel_icon_v1_requests = {
	{ "destroy", "", null },
	{ "set_name", "s", null },
	{ "add_buffer", "oi", &wl_untyped_args },
};
WlInterface xdgToplevelIconV1Interface @weak @export("xdg_toplevel_icon_v1_interface") = {
	.name = "xdg_toplevel_icon_v1", .version = 1,
	.method_count = 3, .methods = &xdg_toplevel_icon_v1_requests[0],
	.event_count = 0, .events = null,
};

// wp_pointer_warp_v1
WlMessage[2] wp_pointer_warp_v1_requests = {
	{ "destroy", "", null },
	{ "warp_pointer", "ooffu", &wl_untyped_args },
};
WlInterface wpPointerWarpV1Interface @weak @export("wp_pointer_warp_v1_interface") = {
	.name = "wp_pointer_warp_v1", .version = 1,
	.method_count = 2, .methods = &wp_pointer_warp_v1_requests[0],
	.event_count = 0, .events = null,
};

// zwlr_layer_shell_v1
WlMessage[2] zwlr_layer_shell_v1_requests = {
	{ "get_layer_surface", "no?ous", &wl_untyped_args[0] },
	{ "destroy", "3", null },
};
WlInterface zwlrLayerShellV1Interface @weak @export("zwlr_layer_shell_v1_interface") = {
	.name = "zwlr_layer_shell_v1", .version = 5,
	.method_count = 2, .methods = &zwlr_layer_shell_v1_requests[0],
	.event_count = 0, .events = null,
};

// zwlr_layer_surface_v1
WlMessage[10] zwlr_layer_surface_v1_requests = {
	{ "set_size", "uu", null },
	{ "set_anchor", "u", null },
	{ "set_exclusive_zone", "i", null },
	{ "set_margin", "iiii", null },
	{ "set_keyboard_interactivity", "u", null },
	{ "get_popup", "o", &wl_untyped_args },
	{ "ack_configure", "u", null },
	{ "destroy", "", null },
	{ "set_layer", "2u", null },
	{ "set_exclusive_edge", "5u", null },
};
WlMessage[2] zwlr_layer_surface_v1_events = {
	{ "configure", "uuu", null },
	{ "closed", "", null },
};
WlInterface zwlrLayerSurfaceV1Interface @weak @export("zwlr_layer_surface_v1_interface") = {
	.name = "zwlr_layer_surface_v1", .version = 5,
	.method_count = 10, .methods = &zwlr_layer_surface_v1_requests[0],
	.event_count = 2, .events = &zwlr_layer_surface_v1_events[0],
};
