// #opt: --use-stdlib=no
module test;

fn bool as_bool()
{
	int x;
	return (bool)&x;
}

fn bool as_not()
{
	int x;
	return !&x;
}

fn bool? as_optional()
{
	int x;
	return (bool)&x;
}

fn void* as_pointer()
{
	int x;
	return (void*)&x; // #error: A pointer or slice to a local variable will be invalid once
}
