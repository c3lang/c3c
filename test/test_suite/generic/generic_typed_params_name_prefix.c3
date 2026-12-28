// #opt: --use-stdlib=no
// #opt: --no-entry
module test;
import foo;
fn int main()
{
	foo::Abc{1, 2} a;
	foo::Def{1, 2} d;
	return 0;
}
module foo <int A, B>;
struct Abc { int x; }
module foo <int A, C>;
struct Def { int x; }
