// #opt: --use-stdlib=no
macro a() @format(+) => a; // #error: Expected an integer compile time constant value.