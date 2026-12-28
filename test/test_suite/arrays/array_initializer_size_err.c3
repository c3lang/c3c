// #opt: --use-stdlib=no
// #opt: --no-entry
fn void main()
{
    const int[3] ARR = {1, 2}; // #error: Too few (2) elements in initializer, expected 3
}