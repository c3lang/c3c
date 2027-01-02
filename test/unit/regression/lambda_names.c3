module lambda_names @test;

alias IntFn = fn int();
alias IntFn1 = fn int(int);
alias DoubleFn1 = fn double(double);
struct Foo { int a; long b; }
struct Bar { int a; }

macro double @infer(#f)
{
	IntFn1 a = #f;
	DoubleFn1 b = #f;
	return a(3) + b(1.5);
}

macro IntFn Foo.make(&self) => fn int() => 1;
macro IntFn Bar.make(&self) => fn int() => 2;

macro IntFn last_offset($Type)
{
	IntFn f;
	$foreach $m : $Type::members:
		f = fn int() => (int)$m.offset;
	$endforeach
	return f;
}

macro IntFn pick(int $n, String $label)
{
	$if $label.len > 100: return fn int() => 0; $endif
	return fn int() => $n;
}
IntFn early_a = pick(1, "a");
IntFn early_b = pick(1, "b");
IntFn early_c = pick(2, "b");

int global = 42;
macro IntFn deref($ptr) => fn int() => *$ptr;
macro IntFn at(String $data) => fn int() => $data[300];
macro IntFn call($f) => fn int() => $f() + 1000;

fn void specializations()
{
	Foo foo;
	Bar bar;
	test::eq(foo.make()(), 1);
	test::eq(bar.make()(), 2);
	test::eq(last_offset(Foo)(), 8);
	test::eq(last_offset(Bar)(), 0);
	test::eq(@infer(fn (x) => x * x), 11.25);

	// Deferred instances differ only in an unread argument.
	test::eq((void*)early_a, (void*)early_b);
	test::eq(early_a(), 1);
	test::eq(early_c(), 2);
	test::eq(deref(&global)(), 42);
	test::eq(call(pick(1, "c"))(), 1001);
	test::eq(call(pick(3, "c"))(), 1003);

	var $a = "";
	$for var $i = 0; $i < 300; $i++: $a = $a +++ "a"; $endfor
	test::eq(at($a +++ "x")(), 'x');
	test::eq(at($a +++ "y")(), 'y');
	test::eq((void*)at($a +++ "x"), (void*)at($a +++ "x"));
}
