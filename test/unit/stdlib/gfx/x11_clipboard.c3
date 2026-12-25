module test::gfx_x11_clipboard @feat(X11_ENABLED & !WAYLAND_ENABLED) @feat(TEST_X11);
import std::gfx @public, std::collections, std::time;

<* Enables the tests that need an X server and the X11 libraries. *>
$featdef TEST_X11;

struct Receiver
{
	XDisplay* display;
	XWindow window;
	Atom property;
}

fn void paste_again_after_aborted_paste() @test
{
	if (catch gfx::init("copy", {})) return;
	defer gfx::finalize();

	char[] text = mem::new_array(char, 20 * mem::MB);
	defer free(text);
	foreach (idx, &letter : text) *letter = (char)('a' + idx % 26);
	GfxDataTransfer copied = { .type = TEXT, .text = (String)text };
	gfx::write_clipboard(&copied)!!;

	Receiver receiver = { .display = x11::xOpenDisplay(null) };
	defer x11::xCloseDisplay(receiver.display);
	XSetWindowAttributes attributes = { .event_mask = x11::PROPERTY_CHANGE_MASK };
	receiver.window = x11::xCreateWindow(receiver.display, x11::xDefaultRootWindow(receiver.display), 0, 0, 1, 1, 0, 0,
		2 /* InputOnly */, null, x11::CW_EVENT_MASK, &attributes);
	receiver.property = x11::xInternAtom(receiver.display, "PASTED", 0);

	List{char} pasted;
	pasted.init(mem);
	defer pasted.free();
	paste(&receiver, &pasted, max_parts: 1);
	assert(pasted.len() > 0 && pasted.len() < text.len, "the text was not sent in parts");
	pasted.clear();
	paste(&receiver, &pasted, max_parts: int::max);
	assert(pasted.array_view() == text, "got %d of %d bytes", pasted.len(), text.len);
}

fn void paste(Receiver* receiver, List{char}* pasted, int max_parts)
{
	XDisplay* display = receiver.display;
	Atom incr = x11::xInternAtom(display, "INCR", 0);
	x11::xConvertSelection(display, x11::xInternAtom(display, "CLIPBOARD", 0),
		x11::xInternAtom(display, "UTF8_STRING", 0), receiver.property, receiver.window, 0);
	x11::xFlush(display);

	bool is_answered;
	int parts;
	Clock start = clock::now();
	while (parts < max_parts)
	{
		assert(start.to_now().to_ms() < 10000, "the paste never finished");
		(void)gfx::wait(time::ms(1));
		while (x11::xPending(display))
		{
			XEvent event;
			x11::xNextEvent(display, &event);
			if (event.type == x11::SELECTION_NOTIFY) is_answered = true;
			if (!is_answered) continue;

			Atom type;
			int format;
			CULong count, bytes_after;
			char* data;
			x11::xGetWindowProperty(display, receiver.window, receiver.property, 0, ~0, 1, 0, &type, &format, &count, &bytes_after, &data);
			x11::xFlush(display);
			defer if (data) x11::xFree(data);
			if (!type || type == incr) continue;
			if (!count) return;
			pasted.push_all(data[:count]);
			parts++;
			if (parts == max_parts) return;
		}
	}
}
