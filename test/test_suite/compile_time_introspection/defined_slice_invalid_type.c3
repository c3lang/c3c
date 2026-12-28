// #opt: --use-stdlib=no
fn void test1()
{
     bool a = $defined(void[]); // #error: You cannot form a slice with elements of type
}
