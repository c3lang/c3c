module test::gfx_window_state @test @feat(WIN32 | (WAYLAND_ENABLED & NO_X11));
import std::gfx @public, std::thread, std::time;

fn void create_many_windows()
{
	if (catch gfx::init("windows", {})) return;
	defer gfx::finalize();
	GfxWindow* first = gfx::create_window("first", 0, 0, 50, 50, {})!!;
	first.user_ptr = &first;
	for (int count = 0; count < 40; count++) gfx::create_window("more", 0, 0, 50, 50, {})!!;
	assert(gfx::_gfx.windows[0] == first);
	assert(first.user_ptr == &first);
}

fn void destroy_window_with_held_input()
{
	if (catch gfx::init("held", {})) return;
	defer gfx::finalize();
	GfxWindow* win = gfx::create_window("held", 0, 0, 50, 50, {})!!;
	win.internal.in_focus = true;
	gfx::_key_callback(win, A, {}, false, true);
	gfx::_mouse_button_callback(win, LEFT, true);
	assert(gfx::is_key_down(A) && gfx::is_mouse_down(LEFT));
	win.destroy();
	assert(!gfx::is_key_down(A));
	assert(!gfx::is_mouse_down(LEFT));
}

fn void answer_clipboard_request_once()
{
	if (catch gfx::init("request", {})) return;
	defer gfx::finalize();
	gfx::request_clipboard(TEXT)!!;
	gfx::request_clipboard(TEXT)!!;
	int answers;
	for (int count = 0; count < 20; count++)
	{
		while (try event = gfx::poll())
		{
			if (event.type == CLIPBOARD_RECEIVED) answers++;
		}
		thread::sleep(5 * time::MS);
	}
	test::eq(answers, 1);
}
