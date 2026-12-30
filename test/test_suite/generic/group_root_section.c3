// #opt: --use-stdlib=no
module foo @test;
fn void a() <Type> {} // #error: A function in a '@test' module section cannot create a generic group
