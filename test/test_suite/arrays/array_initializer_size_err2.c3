// #opt: --use-stdlib=no
// #opt: --no-entry
fn void main()
{
    const int[3] ARR = {1, 2, 3, 4}; // #error:  Too many (4) elements in initializer, expected 3
}