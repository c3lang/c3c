// #opt: --use-stdlib=no
module test;
fn void main()
{
}
module foo <Type X, Type>; // #error: The type of a generic parameter cannot be another generic parameter
struct Abc { int x; }
