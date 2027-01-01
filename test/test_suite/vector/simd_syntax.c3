// #opt: --use-stdlib=no
// #opt: --no-entry
const int LEN = 4;
const bool WIDE = true;

alias Vec4 = int[<4:simd>];
alias Spaced = int[<4 : simd>];
alias ConstLen = int[<LEN:simd>];
alias ExprLen = int[<LEN * 2:simd>];
alias TernaryLen = int[<WIDE ? 8 : 4:simd>];
alias ArrayOfSimd = int[<4:simd>][2];
alias PtrToSimd = int[<4:simd>]*;
alias SimdOfPtr = int*[<2:simd>];
typedef Aligned = int[<4:simd>] @align(32);

$assert Vec4::alignment == 16;
$assert Vec4::typeid != int[<4>]::typeid;
$assert Spaced::typeid == Vec4::typeid;
$assert ConstLen::typeid == Vec4::typeid;
$assert ExprLen::typeid == int[<8:simd>]::typeid;
$assert TernaryLen::typeid == ExprLen::typeid;
$assert ArrayOfSimd::size == 32;
$assert PtrToSimd::inner == Vec4::typeid;
$assert SimdOfPtr::inner == int*::typeid;
$assert Aligned::alignment == 32;

struct Foo
{
	int[<4:simd>] a;
}

macro int[<4:simd>] @make() => { 1, 2, 3, 4 };
fn int[<4:simd>] add(int[<4:simd>] a, int[<4:simd>] b) => a + b;

fn int main()
{
	int simd = 4; // 'simd' is still a regular identifier
	int[<4:simd>] x = { simd, 1, 2, 3 };
	Foo foo = { .a = add(x, @make()) };
	return foo.a[0];
}
