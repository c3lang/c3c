// #opt: --use-stdlib=no
module test;
attrmacro @Bad = @align(3); // #error: Alignment must be a power of two
attrmacro @Outer = @Bad; // #note: Inlined from here
attrmacro @Twice = @Outer; // #note: Inlined from here

int g @Twice; // #note: Inlined from here
