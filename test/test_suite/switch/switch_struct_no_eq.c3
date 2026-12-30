// #opt: --use-stdlib=no
struct Foo
{
	int a;
}
struct Bar
{
	int a;
}
fn bool Bar.eq(&self, Bar other) @operator(==) => self.a == other.a;

typedef InlineFoo = inline Foo;
typedef PlainBar = Bar;

fn void test(Foo f, InlineFoo i, PlainBar p)
{
	switch (f) // #error: Only types that support '==' may be used.
	{
		default: break;
	}
	switch (i) // #error: You cannot switch over 'InlineFoo'
	{
		default: break;
	}
	switch (p) // #error: You cannot switch over 'PlainBar'
	{
		default: break;
	}
}
