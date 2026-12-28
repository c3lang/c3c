// #opt: --use-stdlib=no
module test;
struct Foo { int[<4>] v; }

fn void subscript(int[<4>] v)
{
	v.zw[0] = 3; // #error: multi-element swizzle can't be assigned to
}

fn void member(int[<4>] v)
{
	v.zw.y = 4; // #error: multi-element swizzle can't be assigned to
}

fn void compound(Foo f)
{
	f.v.yx.x += 10; // #error: multi-element swizzle can't be assigned to
}

fn void inc(int[<4>] v)
{
	v.zw[0]++; // #error: multi-element swizzle can't be assigned to
}

fn void defined(int[<4>] v)
{
	$assert !$defined(v.zw[0] = 3);
	$assert !$defined(v.zw.y = 4);
}

fn void valid(int[<4>] v, Foo f)
{
	v.xy = { 1, 2 };
	v.y = 2;
	f.v.x = 1;
	int x = v.zw[0] + v.zw.y;
}
