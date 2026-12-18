module macro_ensure_runtime @test;

faultdef BAD;
int counter;
const double RND = @rnd();

<* @ensure return > 0 *>
macro int pos(int x)
{
	if (x > 100) return 100;
	return x;
}

<* @ensure return > 0 *>
macro int? opos(int x)
{
	if (x < 0) return BAD~;
	return x;
}

<*
 @param [out] p
 @ensure *p == 2
*>
macro void set_after_defer(int* p)
{
	defer *p = 2;
	*p = 1;
}

<* @ensure return == 3 *>
macro int count_once(int x)
{
	counter++;
	return x;
}

<* @ensure $Typeof(return) == int *>
macro inferred(int x) => x;

fn void runtime_ensure() @test
{
	assert(pos(5) == 5);
	assert(pos(500) == 100);
}

fn void optional_fault_skips_ensure() @test
{
	int? x = opos(-3);
	assert(@catch(x) == BAD);
	assert(opos(4)!! == 4);
}

fn void ensure_after_defer() @test
{
	int y;
	set_after_defer(&y);
	assert(y == 2);
}

fn void evaluated_once() @test
{
	counter = 0;
	assert(count_once(3) == 3);
	assert(counter == 1);
	assert(inferred(7) == 7);
}

fn void const_macro_still_folds() @test
{
	assert(RND < 1.0);
}

struct Pair { int a, b; }

<* @ensure return.a < return.b *>
macro Pair make_pair(int a, int b) { return { a, b }; }

<* @ensure return[0] < return[2] *>
macro int[3] make_arr(int a) { return { a, a + 1, a + 2 }; }

fn void aggregate_result() @test
{
	Pair p = make_pair(1, 2);
	assert(p.b == 2);
	int[3] arr = make_arr(4);
	assert(arr[2] == 6);
}
