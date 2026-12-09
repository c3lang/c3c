module test;
struct Outer <Type> { Type thing1; }
struct Inner <Type> { Type thing2; }
struct Ultimate <Type> { Outer{Inner{Type}*} thing3; } // #error: Generic resolution of 'Inner' has become deeply nested

fn void main()
{
	Ultimate{uint} u;
}
