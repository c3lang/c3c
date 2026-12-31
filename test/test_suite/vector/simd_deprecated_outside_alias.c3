// #opt: --use-stdlib=no
alias Foo = int[<4:simd>];
typedef Bar = int[<4:simd>] @align(32);
alias Callback = fn void(int[<4:simd>]);
macro int[<4>] @simd @foo() => {}; // #error: '@simd' is deprecated, use syntax like 'int[<4:simd>]' instead
fn int[<4>] @simd test(int[<4>] x) => x; // #error: '@simd' is deprecated, use syntax like 'int[<4:simd>]' instead
fn void test2()
{
	int[<4>] @simd a; // #error: '@simd' is deprecated, use syntax like 'int[<4:simd>]' instead
	Foo b;
}
struct Baz { int[<4>] @simd a; } // #error: '@simd' is deprecated, use syntax like 'int[<4:simd>]' instead
alias Foo2 = int[<4>] @simd; // #error: '@simd' is deprecated, use syntax like 'int[<4:simd>]' instead
$assert int[<4>] @simd::size == 16; // #error: '@simd' is deprecated, use syntax like 'int[<4:simd>]' instead
