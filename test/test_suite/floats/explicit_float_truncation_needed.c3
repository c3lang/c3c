// #opt: --use-stdlib=no
fn void test()
{
    float x = 0x7FFFFFFFFFFF.0p+400; // #error: The value '3.63419e+134' is out of range for 'float'
}