module xdg_test @feat(POSIX);
import std::io, std::os::posix @public;

fn String? parse(String text, String type)
{
	ByteReader reader;
	reader.init(text);
	return posix::_parse_xdg_config(tmem, &reader, "/home/u", type);
}

fn void absolute_path() @test=> @pool()
{
	test::eq(parse(`XDG_MUSIC_DIR="/mnt/music"`, "MUSIC")!!, "/mnt/music");
}

fn void home_relative_path() @test => @pool()
{
	test::eq(parse(`XDG_DESKTOP_DIR="$HOME/Desktop"`, "DESKTOP")!!, "/home/u/Desktop");
}

fn void home_only() @test => @pool()
{
	test::eq(parse(`XDG_DESKTOP_DIR="$HOME/"`, "DESKTOP")!!, "/home/u/");
}

fn void whitespace_around_assignment() @test => @pool()
{
	test::eq(parse("  \tXDG_MUSIC_DIR \t= \t\"/mnt/music\"  \r", "MUSIC")!!, "/mnt/music");
}

fn void picks_requested_type() @test => @pool()
{
	String text = `# comment
XDG_DESKTOP_DIR="$HOME/Desktop"
XDG_DOWNLOAD_DIR="$HOME/Downloads"
XDG_MUSIC_DIR="$HOME/Music"
`;
	test::eq(parse(text, "DOWNLOAD")!!, "/home/u/Downloads");
	test::eq(parse(text, "MUSIC")!!, "/home/u/Music");
}

fn void type_must_be_followed_by_dir() @test => @pool()
{
	String text = `XDG_MUSICX_DIR="/wrong"
XDG_MUSIC_DIR="/right"
XDG_MUSIC_DIRX="/wrong2"
`;
	test::eq(parse(text, "MUSIC")!!, "/right");
}

fn void last_match_wins() @test => @pool()
{
	String text = `XDG_MUSIC_DIR="/first"
XDG_MUSIC_DIR="/second"
`;
	test::eq(parse(text, "MUSIC")!!, "/second");
}

fn void invalid_later_entry_keeps_earlier() @test => @pool()
{
	String text = `XDG_MUSIC_DIR="/first"
XDG_MUSIC_DIR="relative"
XDG_MUSIC_DIR=/unquoted
`;
	test::eq(parse(text, "MUSIC")!!, "/first");
}

fn void escapes() @test => @pool()
{
	test::eq(parse(`XDG_MUSIC_DIR="/a\"b\\c\$d\``e"`, "MUSIC")!!, "/a\"b\\c$d`e");
	test::eq(parse(`XDG_MUSIC_DIR="$HOME/x\$y"`, "MUSIC")!!, "/home/u/x$y");
}

fn void rejected_values() @test => @pool()
{
	test::@error(parse(`XDG_MUSIC_DIR=""`, "MUSIC"), io::PATH_COULD_NOT_BE_FOUND);
	test::@error(parse(`XDG_MUSIC_DIR="Music"`, "MUSIC"), io::PATH_COULD_NOT_BE_FOUND);
	test::@error(parse(`XDG_MUSIC_DIR="$HOME"`, "MUSIC"), io::PATH_COULD_NOT_BE_FOUND);
	test::@error(parse(`XDG_MUSIC_DIR=/mnt/music`, "MUSIC"), io::PATH_COULD_NOT_BE_FOUND);
	test::@error(parse(`XDG_MUSIC_DIR="/mnt/music`, "MUSIC"), io::PATH_COULD_NOT_BE_FOUND);
	test::@error(parse(`XDG_MUSIC_DIR "/mnt/music"`, "MUSIC"), io::PATH_COULD_NOT_BE_FOUND);
	test::@error(parse(`MUSIC_DIR="/mnt/music"`, "MUSIC"), io::PATH_COULD_NOT_BE_FOUND);
}

fn void not_found() @test => @pool()
{
	test::@error(parse("", "MUSIC"), io::PATH_COULD_NOT_BE_FOUND);
	test::@error(parse(`XDG_DESKTOP_DIR="/d"`, "MUSIC"), io::PATH_COULD_NOT_BE_FOUND);
}

fn void heap_allocator() @test
{
	ByteReader reader;
	reader.init(`XDG_MUSIC_DIR="$HOME/Music"`);
	String s = posix::_parse_xdg_config(mem, &reader, "/home/u", "MUSIC")!!;
	defer free(s);
	test::eq(s, "/home/u/Music");
}
