module test;
fn void main()
{
}
module foo <int X>;
struct Abc { int x; }
module foo <int X>; // #error: The generic parameter types may only be declared in one place
struct Def { int x; }
