// #opt: --use-stdlib=no
// #opt: --no-entry
fn int f(int... x = { 1, 2 }) => 0; // #error: Variadic parameters cannot have a default value

macro int @m(int a, int... x = { 1 }) => 0; // #error: Variadic parameters cannot have a default value

fn void main()
{
}
macro int @n(int... x = ...) => 0; // #error: Variadic parameters cannot have a default value
