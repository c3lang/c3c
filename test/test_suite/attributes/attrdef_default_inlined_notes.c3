// #opt: --use-stdlib=no
module test;
attrmacro @Al(int x = "abc") = @align(x); // #error: You cannot cast 'String' to 'int'
int a @Al; // #note: Inlined from here
