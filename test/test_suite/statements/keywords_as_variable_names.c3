// #opt: --use-stdlib=no
fn void test()
{
	int int = 4; // #error: A type cannot be used as a variable name
}
fn void main()
{
	int default = 3; // #error: You cannot use a keyword as variable name
}