// #opt: --use-stdlib=no
module test;
fn void main()
{
}
module foo <int Type>; // #error: constant identifier was expected after the type
struct Abc { int x; }
