// #opt: --use-stdlib=no
// #opt: --no-entry
fn int foo(int a) => a;
alias FooFn = fn int(int a);

fn void main()
{
	$assert !$defined($Typeof(foo)::cname);
	$assert $defined($reflect(foo).cname);
}

fn void main2()
{
	$Typeof(foo)::cname; // #error: 'cname' is not a valid property for 'fn int(int)'
}

fn void main3()
{
	$Typeof(&foo)::cname; // #error: 'cname' is not a valid property for 'fn int(int)'
}

fn void main4()
{
	FooFn::cname; // #error: 'cname' is not a valid property for 'FooFn'
}
