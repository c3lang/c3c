// #opt: --use-stdlib=no
module test;
struct Foo { int a; }

fn void addr(Foo** pp)
{
	int* p = &pp.a; // #error: no member or method 'a' on 'Foo*'
}

fn void assign(Foo** pp)
{
	pp.a = 4; // #error: no member or method 'a' on 'Foo*'
}

fn void read(Foo** pp)
{
	int x = pp.a; // #error: no member or method 'a' on 'Foo*'
}

fn void single(Foo* fp)
{
	int* q = &fp.a;
	fp.a = 1;
	int y = fp.a;
}
