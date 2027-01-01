// #opt: --use-stdlib=no
// #opt: --no-entry
struct Foo { int a; }
alias SimdVec = char[<4:simd>];
typedef Aligned = char[<4>] @align(32);
$assert Aligned::alignment == 32;
typedef SimdAligned = char[<4:simd>] @align(32);
$assert SimdAligned::alignment == 32;
$assert SimdAligned::inner == SimdVec::typeid;

macro char[<4>] @vec() @const => { 1, 2, 3, 4 };
macro char[<4>]? @opt() => { 5, 6, 7, 8 };
macro char[<2>][2] @arr() => { { 1, 2 }, { 3, 4 } };
macro char[<4>] Foo.@method(self) => { 9, 10, 11, 12 };
macro char[<4>] char[<4>].@next(self) => self + 1;
macro SimdVec @simd_vec() => { 1, 2, 3, 4 };
macro char[<4>].@first(self) => self[0];

const char[<4>] VEC = @vec();
$assert VEC[2] == 3;

fn int main()
{
	char[<4>] a = @vec();
	char[<4>]? b = @opt();
	char[<2>][2] c = @arr();
	Foo foo;
	char[<4>] d = foo.@method();
	char e = a.@next().@first();
	SimdVec f = @simd_vec();
	return 0;
}
