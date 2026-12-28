// #opt: --use-stdlib=no
fn void test()
{
    float x = 0x7FFFFFFFFFFF.0p+40000; // #error: The float value is out of range.

}