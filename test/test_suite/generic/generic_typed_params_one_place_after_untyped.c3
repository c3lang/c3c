module test;
fn void main()
{
}
module foo <A>;
macro get() => A;
module foo <int A>;
struct Abc { int x; }
module foo <char A>; // #error: The generic parameter types may only be declared in one place
struct Def { int x; }
