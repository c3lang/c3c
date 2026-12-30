// #opt: --use-stdlib=no
// #opt: --strip-unused=no
fn int testReturnWithConditional()
{
    int i = 0;
    if (i > 0)
    {
        return 1;
    }
    else
    {
        return 2;
    }
}