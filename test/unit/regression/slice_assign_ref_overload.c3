module slice_assign_ref_overload @test;
import std::collections::list;

alias Pair = int[2];

macro @fill(#x, v) { #x[0..1] = v; }

fn void slice_assign_through_ref_overload()
{
	List{Pair} l;
	defer l.free();
	l.push({ 1, 2 });
	l.push({ 3, 4 });
	l[1][0..1] = 9;
	assert(l[1] == { 9, 9 });
	@fill(l[0], 7);
	assert(l[0] == { 7, 7 });
	int[] s = l[0][..];
	s[1] = 6;
	assert(l[0][1] == 6);
}
