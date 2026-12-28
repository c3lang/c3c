// #opt: --use-stdlib=no

fn void test2()
{
     bool b = $defined(void[*]); // #error:  You cannot form an array with elements of type
}
