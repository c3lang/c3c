// #opt: --use-stdlib=no
// #opt: --no-entry
fn int main()
{
    if (int a) {}     // #error: Expected a declaration with initializer
    return 0;
}
