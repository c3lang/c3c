module test;
fn void main()
{
}
module foo <FOO, int BAR>;
struct Abc { int x; }
module foo <int FOO, BAR>; // #error: The generic parameter types may only be declared in one place
struct Def { int x; }
