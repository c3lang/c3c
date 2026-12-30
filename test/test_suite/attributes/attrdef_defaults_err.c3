// #opt: --use-stdlib=no
attrmacro @Bad(a = 1, b) = @tag("a", a), @tag("b", b); // #error: cannot follow one with a default
attrmacro @Opt(a, b = 2) = @tag("a", a), @tag("b", b);

fn void foo() @Opt { } // #error: Expected 1 to 2 parameter(s)
fn void bar() @Opt(1, 2, 3) { } // #error: Expected 1 to 2 parameter(s)
