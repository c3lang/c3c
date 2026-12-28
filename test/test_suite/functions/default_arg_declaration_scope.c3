// #opt: --use-stdlib=no
// #opt: --no-entry
int x = 1;

fn int test(int a = x) => a;

fn int rec(int a = rec(1)) => a;

fn void main()
{
	String x = "abc";
	test();
	rec();
}
