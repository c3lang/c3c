// #opt: --use-stdlib=no
module test;
extern int a @weaklink;
extern int b @weaklink;
int c;
struct Foo { bool x; int y; }
bitstruct Bits : char { bool x : 0; int y : 1..3; }

bool found = (bool)&c;
bool missing = (bool)&a; // #error: must be a constant value
bool missing_not = !&a; // #error: must be a constant value
bool same = &a == &b; // #error: must be a constant value
int as_int = (int)(bool)&a; // #error: must be a constant value
Foo in_struct = { (bool)&a, 1 }; // #error: must be a constant value
Bits in_bitstruct = { .x = (bool)&a, .y = 1 }; // #error: must be a constant value
enum Ee : (bool x)
{
	AA { (bool)&a } // #error: must be constant expressions
}
