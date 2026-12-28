// #opt: --use-stdlib=no
// #opt: --strip-unused=no
fn void testNoReturn()
{
    int i = 0;
    i = -i;
}

fn int testReturn()
{
    int i = 0;
    return i;
}