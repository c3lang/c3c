module test::gfx_win32_clipboard @test @feat(WIN32);
import std::gfx, std::time;

fn void copy_and_paste_text()
{
	foreach (text : (String[]) { "hello", "", "a", "héllo wörld €", "😀 surrogates 😀" })
	{
		GfxDataTransfer copied = { .type = TEXT, .text = text };
		// The clipboard may be in use, or missing in a service.
		if (catch gfx::write_clipboard(&copied)) return;
		if (try pasted = gfx::read_clipboard(tmem, TEXT)) test::eq(pasted.text, text);
	}
}

fn void request_copied_text()
{
	if (catch gfx::init("request", {})) return;
	defer gfx::finalize();
	GfxDataTransfer copied = { .type = TEXT, .text = "héllo" };
	if (catch gfx::write_clipboard(&copied)) return;
	gfx::request_clipboard(TEXT)!!;
	while (try event = gfx::wait(time::sec(1)))
	{
		if (event.type != CLIPBOARD_RECEIVED) continue;
		test::eq(event.clipboard.data.text, "héllo");
		return;
	}
	assert(false, "no answer");
}
