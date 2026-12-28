// #opt: --use-stdlib=no
// #opt: --no-entry
module test;

attrmacro @Line(line = $$LINE) = @tag("line", line);
attrmacro @BodyLine = @tag("line", $$LINE);
attrmacro @Outer = @Line;
attrmacro @OuterBody = @BodyLine;

fn void a() @Line {}
fn void b() @BodyLine {}
fn void c() @Outer {}
fn void d() @OuterBody {}

fn void main()
{
	$assert a.get_tag("line") == 8;
	$assert b.get_tag("line") == 9;
	$assert c.get_tag("line") == 10;
	$assert d.get_tag("line") == 11;
}
