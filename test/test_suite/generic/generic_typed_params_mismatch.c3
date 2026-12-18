module test;
import foo;
fn void main()
{
	foo::Bar{3} x;
}
module foo;
struct Bar <int CONST>
{
	int[CONST] x;
}
fn long get_val() <long CONST> // #error: The generic parameter types may only be declared in one place
{
	return CONST;
}
