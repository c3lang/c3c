// #opt: --use-stdlib=no
// #opt: --no-entry
module test;

const DEFAULT_MOD @private = "ctrl";

attrmacro @Shortcut(key, modifiers = "") = @tag("key", key), @tag("modifiers", modifiers);
attrmacro @Mod(key, String modifiers = DEFAULT_MOD) = @tag("key", key), @tag("modifiers", modifiers);
attrmacro @Pair(a, b = a) = @tag("a", a), @tag("b", b);
attrmacro @Line(line = $$LINE) = @tag("line", line);

fn void foo() @Shortcut("a") {}
fn void bar() @Shortcut("b", "shift") {}
fn void baz() @Mod("c") {}
fn void qux() @Pair(3) {}
fn void quux() @Line {}

fn void main()
{
	$assert foo.get_tag("key") == "a" && foo.get_tag("modifiers") == "";
	$assert bar.get_tag("key") == "b" && bar.get_tag("modifiers") == "shift";
	$assert baz.get_tag("modifiers") == "ctrl";
	$assert qux.get_tag("a") == 3 && qux.get_tag("b") == 3;
	$assert quux.get_tag("line") == 14;
}
