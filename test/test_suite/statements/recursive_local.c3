// #opt: --use-stdlib=no
// #opt: --no-entry
fn int main()
{
    int[test()] test; // #error: Recursive definition of 'test'
}