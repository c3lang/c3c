// #opt: --use-stdlib=no
// #opt: --strip-unused=no
macro void hello($bar)
{
    $bar;
}
const FOO = 1 + 2;
fn void test()
{
    var $Foo = int;
    var $Bar = $Foo;
    $Bar x;
    hello(1);
    var $foo = 1;
    $foo;
    FOO;
}

