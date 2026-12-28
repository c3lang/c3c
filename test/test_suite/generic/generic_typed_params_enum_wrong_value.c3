// #opt: --use-stdlib=no
// #opt: --no-entry
module test;
import foo;
enum Opt { NONE, ENABLE }
fn void main()
{
	foo::Holder{3} h; // #error: Implicitly casting 'int' to 'Opt' is not permitted
}
module foo <Opt OPTS>;
import test;
struct Holder { int x; }
