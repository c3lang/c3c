module macro_hash_ref_access @test;
import std::collections::list;

struct Foo { int a; int[3] arr; }

macro @addr_a(#x) => &#x.a;
macro @addr_arr(#x, i) => &#x.arr[i];
macro @set_a(#x) { #x.a = 5; }
macro @read_a(#x) => #x.a;

fn void addr_through_array_element()
{
	Foo[2] fs;
	int* p = @addr_a(fs[1]);
	assert(p == &fs[1].a);
	*p = 3;
	assert(fs[1].a == 3);
	assert(@addr_arr(fs[1], 2) == &fs[1].arr[2]);
}

fn void addr_through_ref_overload()
{
	List{Foo} l;
	defer l.free();
	l.push({});
	assert(@addr_a(l[0]) == &l[0].a);
}

fn void assign_through_hash()
{
	Foo[2] fs;
	@set_a(fs[0]);
	assert(fs[0].a == 5);
	List{Foo} l;
	defer l.free();
	l.push({});
	@set_a(l[0]);
	assert(l[0].a == 5);
	assert(@read_a(l[0]) == 5);
}

struct Bag { Foo[4] f; }
fn Foo* Bag.ref(&self, usz i) @operator(&[]) => &self.f[i];
fn usz Bag.len(&self) @operator(len) => 4;
struct Grid { Bag[2] rows; }
fn Bag* Grid.ref(&self, usz i) @operator(&[]) => &self.rows[i];
fn usz Grid.len(&self) @operator(len) => 2;

macro bool @has_a(#x) => $defined(#x.a);
macro @addr_sub0(#x) => &#x[0];
macro @set_sub0_a(#x, v) { #x[0].a = v; }

fn void read_through_ref_only_overload()
{
	Bag b;
	b.f[1].a = 7;
	assert(b[1].a == 7);
	assert(@read_a(b[1]) == 7);
	assert($defined(b[1].a));
	assert(@has_a(b[1]));
}

fn void nested_subscript_through_hash()
{
	Grid g;
	assert(&g[1][0] == @addr_sub0(g[1]));
	@set_sub0_a(g[1], 9);
	assert(g.rows[1].f[0].a == 9);
}

alias IntList = List{int};
alias ListList = List{IntList};

macro @set_sub0(#x, v) { #x[0] = v; }
macro @add_sub0(#x, v) { #x[0] += v; }

fn void assign_to_subscript_of_hash()
{
	int[2][2] g2;
	@set_sub0(g2[1], 3);
	@add_sub0(g2[1], 4);
	assert(g2[1][0] == 7);
	ListList ll;
	defer { foreach (&l : ll) l.free(); ll.free(); }
	ll.push({});
	ll[0].push(1);
	@set_sub0(ll[0], 5);
	assert(ll[0][0] == 5);
}
