module std::test;

struct Foo { char c; char[4] a; int i; }
struct Inner { int c; int d; }
struct Outer @align(16) { int a; Inner in; }
char[4] gb;
uint gu;

fn void unaligned_store_cast() { char[4] b; $$unaligned_store((uint*)&b, 7u, 4, false); } // #error: The alignment 4 is greater than the alignment 1
fn void unaligned_store_overaligned() { uint x; $$unaligned_store(&x, 7u, 8, false); } // #error: The alignment 8 is greater than the alignment 4
fn void unaligned_store_element() { char[8] b @align(8); $$unaligned_store((uint*)&b[2], 7u, 4, false); } // #error: The alignment 4 is greater than the alignment 2
fn void unaligned_store_member() { Foo foo; $$unaligned_store((uint*)&foo.a, 7u, 4, false); } // #error: The alignment 4 is greater than the alignment 1
fn void unaligned_store_nested() { Outer o; $$unaligned_store(&o.in.c, 1, 8, false); } // #error: The alignment 8 is greater than the alignment 4
fn void unaligned_store_global() { $$unaligned_store(&gu, 7u, 8, false); } // #error: The alignment 8 is greater than the alignment 4
fn void unaligned_store_void() { char[4] b; $$unaligned_store((void*)&b, 7u, 4, false); } // #error: The alignment 4 is greater than the alignment 1
fn void atomic_store_cast() { char[4] b; $$atomic_store((uint*)&b, 7u, false, 6, 4); } // #error: The alignment 4 is greater than the alignment 1
fn void atomic_store_overaligned() { uint x; $$atomic_store(&x, 7u, false, 6, 8); } // #error: The alignment 8 is greater than the alignment 4
fn void atomic_store_global() { $$atomic_store((uint*)&gb, 7u, false, 6, 4); } // #error: The alignment 4 is greater than the alignment 1
fn void unaligned_load_cast() { char[4] b; uint v = $$unaligned_load((uint*)&b, 4, false); } // #error: The alignment 4 is greater than the alignment 1
fn void unaligned_load_overaligned() { uint x; uint v = $$unaligned_load(&x, 8, false); } // #error: The alignment 8 is greater than the alignment 4
fn void atomic_load_cast() { char[4] b; uint v = $$atomic_load((uint*)&b, false, 6, 4); } // #error: The alignment 4 is greater than the alignment 1
fn void atomic_load_global() { uint v = $$atomic_load(&gu, false, 6, 8); } // #error: The alignment 8 is greater than the alignment 4

fn void valid(uint* p)
{
	char[8] b @align(8);
	uint x;
	Outer o;
	$$unaligned_store(&o.in.d, 1, 8, false);
	$$unaligned_store((uint*)&b[4], 7u, 4, false);
	$$unaligned_store(&x, 7u, 4, false);
	$$unaligned_store(p, 7u, 8, false);
	$$atomic_store((uint*)&b, 7u, false, 6, 0);
	$$atomic_store(p, 7u, false, 6, 8);
	@atomic_store(*(uint*)&b[1], 7u, $alignment: 1);
	uint v = $$unaligned_load((uint*)&b[4], 4, false);
	v = $$atomic_load((uint*)&b, false, 6, 0);
	int d = $$atomic_load(&o.in.d, false, 6, 8);
	v = $$unaligned_load(p, 8, false);
}
