module test::gfx_win32_clipboard @test @feat(WIN32);
import std::gfx;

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
