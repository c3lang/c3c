module member_access_paths;

faultdef BAD_MIX;

enum Weighted : int (int weight, String name)
{
	AA { 3, "a" },
	BB { 7, "b" },
}

fn int Weighted.twice(self) => self.weight * 2;
fn int Weighted.by_ref(&self) => self.weight;

struct Big { long[6] v; }

interface Speaker
{
	fn int speak(int x) @optional;
	fn Big? mix(int a, String s, Big b, int[<4>] v, any x, int... rest) @optional;
	fn void bump() @optional;
}

struct Dog (Speaker) { int a; }
struct Cat (Speaker) { int a; }

fn int Dog.speak(&self, int x) @dynamic => self.a + x;
fn void Dog.bump(&self) @dynamic { self.a++; }
fn Big? Dog.mix(&self, int a, String s, Big b, int[<4>] v, any x, int... rest) @dynamic
{
	if (a < 0) return BAD_MIX~;
	b.v[5] = a + (long)s.len + v[2] + *(int*)x.ptr + (long)rest.len + self.a;
	return b;
}

struct Inner { int q; int[] slice; }
struct Outer { inline Inner base; int pad; Inner in; }

alias IntFn = fn int(int);
fn int dbl(int x) => x * 2;
fn sz count(int[] a) => a.len;
fn Speaker as_speaker(Dog* d) => d;

fn void enum_values_through_pointers() @test
{
	Weighted e = BB;
	Weighted* p = &e;
	Weighted** pp = &p;
	assert(p.weight == 7 && (*pp).name == "b");
	assert(p.twice() == 14 && e.by_ref() == 7);
	Weighted[2] list = { AA, BB };
	int i = 1;
	assert(list[i].name == "b" && (&list[0]).weight == 3);
}

fn void interface_method_refs() @test
{
	Dog d = { 4 };
	Cat k;
	Speaker s = &d;
	Speaker t = &k;
	Speaker* ps = &s;
	assert((void*)&s.speak == (void*)&Dog.speak);
	assert(&t.speak == null);
	assert((void*)&ps.speak == (void*)&Dog.speak && ps.speak(1) == 5);
	assert((void*)&as_speaker(&d).speak == (void*)&Dog.speak);
}

fn void dynamic_call_arguments() @test
{
	Dog d = { 4 };
	Speaker s = &d;
	Big b = { .v[0] = 11 };
	int q = 9;
	s.bump();
	Big r = s.mix(1, "abc", b, { 1, 2, 3, 4 }, &q, 1, 2)!!;
	assert(r.v[0] == 11 && r.v[5] == 23 && b.v[5] == 0);
	assert(@catch(s.mix(-1, "", b, {}, &q)) == BAD_MIX);
}

fn void members_through_pointers() @test
{
	Outer o;
	Outer* p = &o;
	p.in.q = 3;
	p.q = 4;
	int* pq = &p.in.q;
	(*pq)++;
	assert(o.in.q == 4 && o.base.q == 4);
	int[] sl = { 1, 2, 3 };
	int[]* psl = &sl;
	p.in.slice = sl;
	assert(psl.len == 3 && psl.ptr == sl.ptr && (*psl)[1] == 2 && p.in.slice.len == 3);
	any v = &o;
	any* pv = &v;
	assert(pv.ptr == &o && pv.type == Outer::typeid);
}

fn void calls_and_conditionals() @test
{
	IntFn[2] fns = { &dbl, fn int(int x) => x + 1 };
	int i = 1;
	int zero;
	int* none = null;
	assert(fns[0](5) == 10 && fns[i](5) == 6);
	assert((zero ?: 7) == 7 && (none ?: &i) == &i);
	int? opt = BAD_MIX~;
	bool? negated = !opt;
	assert(@catch(negated) == BAD_MIX);
	assert(count({ i, 3, 4 }) == 3);
}

fn void erased_declarations() @test
{
	int n;
	int sum;
	for (int unused @if(false), n = 1; n < 3; n++) sum += n;
	for (var $k = 3; n < 5; n++) sum += $k;
	assert(sum == 9);
}
