module lambda_mix;
import lambda_mix::shared;

struct Foo @local { int a; }

const int VALUE @local = 1;
macro shared::IntFn local_fn() @local => fn int() => VALUE;
fn int helper() @local
{
	shared::IntFn f = fn int() { static int n = VALUE; return n; };
	return f();
}

fn int one_result()
{
	$expand("shared::IntFn f = fn int() => VALUE;");
	if (helper() != VALUE || f() != VALUE || local_fn()() != VALUE) return 0;
	Foo[2] a;
	Foo[2] b = a;
	Foo[2] c = a;
	c[1].a = 1;
	int ok = mem::equals(a[..], b[..]) && !mem::equals(a[..], c[..]) ? 100 : 0;
	return ok + shared::pick(1)();
}
