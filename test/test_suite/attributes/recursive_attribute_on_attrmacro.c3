// #opt: --use-stdlib=no
// #opt: --no-entry
module test;

// The attribute is applied to its own declaration through another attribute.
attrmacro @Foo @Bar = @deprecated("x"); // #error: Recursive declaration of attribute '@Foo'
attrmacro @Bar = @Foo;

// The same with a longer chain.
attrmacro @Abc @Def = @deprecated("x"); // #error: Recursive declaration of attribute '@Abc'
attrmacro @Def = @Ghi;
attrmacro @Ghi = @Abc;

fn void main() {}
