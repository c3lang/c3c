// #opt: --use-stdlib=no
// #opt: --no-entry
module test;

const X = m();
macro m() => foo.get_tag("line");
attrmacro @Line(line = $$LINE) = @tag("line", line);
fn void foo() @Line {}
const Y = n();
macro n() => G;
const G = $$LINE;

fn void main()
{
	$assert X == 6;
	$assert Y == 9;
}
