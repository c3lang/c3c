// #opt: --use-stdlib=no
module foo @benchmark;
fn void a() <Type> {} // #error: A function in a '@benchmark' module section cannot create a generic group
