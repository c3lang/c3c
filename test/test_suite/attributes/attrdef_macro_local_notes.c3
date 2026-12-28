// #opt: --use-stdlib=no
// #opt: --no-entry
module test;
attrmacro @Ex = @export("foo"); // #error: '@export' is not a valid local variable attribute

macro m()
{
	int x @Ex = 1; // #note: Inlined from here
	return x;
}

macro m2() => m(); // #note: Inlined from here

fn void main()
{
	m2(); // #note: Inlined from here
}
