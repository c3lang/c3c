module list_test @test;
import std::collections::list;

alias IntList = List{int};
alias PtrList = List{void*};

struct Overalign
{
	float[<4>] x @align(128);
}
alias Vec3 = int[<3>];
fn void veclist()
{
	List{Vec3} values;
    List{Vec3} new_vertices;
	values.init(mem, 200);
	new_vertices.init(mem);
	defer new_vertices.free();
	defer values.free();
	Vec3 x = {1,2,3};
	for (int i = 0; i < 20; i++) new_vertices.push(x);
    values.clear();
    values.add_all(&new_vertices);
    Vec3* entries = new_vertices.entries;
    foreach (Vec3 entry : new_vertices)
    {
        assert(entry == x);
    }
    foreach (Vec3 entry : values)
    {
        assert(entry == x);
    }
}

alias Vec4 = int[<4>] @simd;
fn void veclist_simd()
{
	List{Vec4} values;
    List{Vec4} new_vertices;
	values.init(mem, 200);
	new_vertices.init(mem);
	defer new_vertices.free();
	defer values.free();
	Vec4 x = {1,2,3,5};
	for (int i = 0; i < 20; i++) new_vertices.push(x);
    values.clear();
    values.add_all(&new_vertices);
    Vec4* entries = new_vertices.entries;
    foreach (Vec4 entry : new_vertices)
    {
        assert(entry == x);
    }
    foreach (Vec4 entry : values)
    {
        assert(entry == x);
    }
}

alias OveralignList = List{Overalign};
fn void overaligned_type()
{
	OveralignList l;
	defer l.free();

	Overalign y;
	for (int i = 0; i < 1000; i++) l.push(y);
	assert((sz)l.get_ref(2) - (sz)l.get_ref(1) == Overalign::size);
}

fn void remove_at()
{
	IntList test;
	test.init(mem);
	defer test.free();
	test.push_all({ 1, 2, 3, 4 });
	test::eq(test.array_view(), (int[]){ 1, 2, 3, 4 });
	test.remove_at(0);
	test::eq(test.array_view(), (int[]){ 2, 3, 4 });
	test.remove_at(1);
	test::eq(test.array_view(), (int[]){ 2, 4 });
	test.remove_at(1);
	test::eq(test.array_view(), (int[]){ 2 });
	test.remove_at(0);
	test::eq(test.array_view(), (int[]){ });
}

fn void remove_unordered_at()
{
	IntList test;
	test.init(mem);
	defer test.free();
	test.push_all({ 1, 2, 3, 4 });
	test::eq(test.array_view(), (int[]){ 1, 2, 3, 4 });
	test.remove_unordered_at(0);
	test::eq(test.array_view(), (int[]){ 4, 2, 3 });
	test.remove_unordered_at(1);
	test::eq(test.array_view(), (int[]){ 4, 3 });
	test.remove_unordered_at(1);
	test::eq(test.array_view(), (int[]){ 4 });
	test.remove_unordered_at(0);
	test::eq(test.array_view(), (int[]){ });
}

fn void delete_contains_index()
{
	IntList test;

	test.push_all({ 1, 2 });
	assert(test.contains(1));
	assert(test.contains(2));
	assert(!test.contains(0));
	assert(!test.contains(3));
	assert(test.array_view() == { 1, 2 });
	test.push(3);
	assert(test.array_view() == { 1, 2, 3 });
	assert(test.contains(3));
	test[0] = 10;
	assert(test.contains(10));
	test.remove_item(10);
	assert(test.array_view() == { 2, 3 });
	assert(!test.contains(1));
	assert(test.contains(2));
	assert(test.len() == 2);
	test.push(0);
	test.insert_at(0, 0);
	assert(test.array_view() == { 0, 2, 3, 0 });
	assert(test.index_of(0)!! == 0);
	assert(test.rindex_of(0)!! == 3);
	test.remove_item(0);
	assert(test.len() == 2);
	assert(test.array_view() == { 2, 3 });
}

fn void compact()
{
	PtrList test;
	test.push_all({ null, &test });
	assert(test.compact_count() == 1);
	test.push(null);
	assert(test.compact_count() == 1);
	assert(test.len() == 3);
	assert(test.compact() == 2);
	assert(test.len() == 1);
	assert(test.compact() == 0);
}

fn void compact_runs()
{
	PtrList test;
	int a;
	int b;
	int c;
	test.push_all({ null, null, &a, null, null, &b, &c, null });
	assert(test.compact() == 5);
	assert(test.len() == 3);
	assert(test[0] == &a);
	assert(test[1] == &b);
	assert(test[2] == &c);
	assert(test.compact() == 0);
	test.clear();
	test.push_all({ null, null, null });
	assert(test.compact() == 3);
	assert(test.len() == 0);
}

fn void remove_item_many()
{
	IntList test;
	test.push_all({ 1, 2, 2, 3, 2, 2, 2, 4, 2 });
	assert(test.remove_item(2) == 6);
	assert(test.array_view() == { 1, 3, 4 });
	assert(test.remove_item(2) == 0);
	assert(test.array_view() == { 1, 3, 4 });
	test.clear();
	test.push_all({ 5, 5, 5 });
	assert(test.remove_item(5) == 3);
	assert(test.len() == 0);
	assert(test.remove_item(5) == 0);
	test.push_all({ 7, 5, 5, 8, 5 });
	assert(test.remove_item(5) == 3);
	assert(test.array_view() == { 7, 8 });
}

fn void insert_at_positions()
{
	IntList test;
	test.insert_at(0, 3);
	test.insert_at(0, 1);
	test.insert_at(1, 2);
	test.insert_at(3, 4);
	assert(test.array_view() == { 1, 2, 3, 4 });

	// Insert in the middle across several capacity growths, compare with a plain array.
	test.clear();
	int[300] expected;
	for (int i = 0; i < 300; i++)
	{
		sz index = test.len() / 2;
		test.insert_at(index, i);
		for (sz j = i; j > index; j--) expected[j] = expected[j - 1];
		expected[index] = i;
	}
	assert(test.len() == 300);
	for (sz i = 0; i < 300; i++) assert(test[i] == expected[i]);
}

fn void insert_at_overaligned()
{
	List{Overalign} test;
	test.push_front({ { 3, 3, 3, 3 } });
	test.push_front({ { 1, 1, 1, 1 } });
	test.insert_at(1, { { 2, 2, 2, 2 } });
	test.insert_at(3, { { 4, 4, 4, 4 } });
	assert(test.len() == 4);
	for (sz i = 0; i < 4; i++) assert(test[i].x[0] == (float)(i + 1));
}

fn void push_growth()
{
	IntList test;
	for (int i = 0; i < 1000; i++) test.push(i);
	assert(test.len() == 1000);
	for (int i = 0; i < 1000; i++) assert(test[i] == i);
}

fn void reverse()
{
	IntList test;

	test.reverse();
	test.push_all({ 1, 2 });
	test.push(3);
	assert(test.array_view() == { 1, 2, 3});
	test.reverse();
	assert(test.array_view() == { 3, 2, 1 });
	test.push(10);
	assert(test.array_view() == { 3, 2, 1, 10 });
	test.reverse();
	assert(test.array_view() == { 10, 1, 2, 3 });
}

fn void remove_if()
{
	IntList test;
	sz removed;

	test.push_all({ 1, 11, 2, 10, 20 });
	removed = test.remove_if(&filter);
	assert(removed == 3);
	assert(test.array_view() == {1, 2});

	test.clear();
	test.push_all({ 1, 11, 2, 10, 20 });
	removed = test.remove_if(&select);
	assert(removed == 2);
	assert(test.array_view() == {11, 10, 20});

	// Verify each element is evaluated strictly once
	call_count = 0;
	test.clear();
	test.push_all({ 1, 2, 3, 4, 5, 6, 7 });
	removed = test.remove_if(&counting_filter);
	assert(call_count == 7);
	assert(removed == 4);
	assert(test.array_view() == { 2, 4, 6 });

	// Remove none
	test.clear();
	test.push_all({ 2, 4, 6 });
	removed = test.remove_if(&counting_filter);
	assert(removed == 0);
	assert(test.array_view() == { 2, 4, 6 });

	// Remove all
	test.clear();
	test.push_all({ 1, 3, 5 });
	removed = test.remove_if(&counting_filter);
	assert(removed == 3);
	assert(test.len() == 0);

	// Empty list
	test.clear();
	removed = test.remove_if(&counting_filter);
	assert(removed == 0);
	assert(test.len() == 0);
}

fn void init_with_array()
{
	IntList foo;
	foo.init_with_array(mem, { 1, 2, 3});
	defer foo.free();
	assert(foo.len() == 3);
	assert(foo[2] == 3);
}

fn void init_with_temp_array()
{
	IntList foo;
	foo.tinit_with_array({ 1, 2, 3});
	assert(foo.len() == 3);
	assert(foo[2] == 3);
}

fn void remove_using_test()
{
	IntList test;
	sz removed;

	test.push_all({ 1, 11, 2, 10, 20 });
	removed = test.remove_using_test(fn bool(i, ctx) => *i >= *(int*)ctx, &&10);
	assert(removed == 3);
	assert(test.array_view() == {1, 2});

	test.clear();
	test.push_all({ 1, 11, 2, 10, 20 });
	removed = test.remove_using_test(fn bool(i, ctx) => *i < *(int*)ctx, &&10);
	assert(removed == 2);
	assert(test.array_view() == {11, 10, 20});
}

fn void retain_if()
{
	IntList test;
	sz removed;

	test.push_all({ 1, 11, 2, 10, 20 });
	removed = test.retain_if(&select);
	assert(removed == 3);
	assert(test.array_view() == {1, 2});

	test.clear();
	test.push_all({ 1, 11, 2, 10, 20 });
	removed = test.retain_if(&filter);
	assert(removed == 2);
	assert(test.array_view() == {11, 10, 20});

	// Verify each element is evaluated strictly once
	call_count = 0;
	test.clear();
	test.push_all({ 1, 2, 3, 4, 5, 6, 7 });
	removed = test.retain_if(&counting_filter);
	assert(call_count == 7);
	assert(removed == 3);
	assert(test.array_view() == { 1, 3, 5, 7 });

	// Retain all
	test.clear();
	test.push_all({ 1, 3, 5 });
	removed = test.retain_if(&counting_filter);
	assert(removed == 0);
	assert(test.array_view() == { 1, 3, 5 });

	// Retain none
	test.clear();
	test.push_all({ 2, 4, 6 });
	removed = test.retain_if(&counting_filter);
	assert(removed == 3);
	assert(test.len() == 0);

	// Empty list
	test.clear();
	removed = test.retain_if(&counting_filter);
	assert(removed == 0);
	assert(test.len() == 0);
}

fn void retain_using_test()
{
	IntList test;
	sz removed;

	test.push_all({ 1, 11, 2, 10, 20 });
	removed = test.remove_using_test(fn bool(i, ctx) => *i >= *(int*)ctx, &&10);
	assert(removed == 3);
	assert(test.array_view() == {1, 2});

	test.clear();
	test.push_all({ 1, 11, 2, 10, 20 });
	removed = test.remove_using_test(fn bool(i, ctx) => *i < *(int*)ctx, &&10);
	assert(removed == 2);
	assert(test.array_view() == {11, 10, 20});
}

fn void remove_using_test_calls_filter_once()
{
	IntList test;
	int calls;

	test.push_all({ 1, 2, 3, 4, 5, 6, 7 });
	test::eq(test.remove_using_test(&counting_test, &calls), 4);
	test::eq(test.array_view(), (int[]){ 2, 4, 6 });
	test::eq(calls, 7);
}

fn void retain_using_test_calls_filter_once()
{
	IntList test;
	int calls;

	test.push_all({ 1, 2, 3, 4, 5, 6, 7 });
	test::eq(test.retain_using_test(&counting_test, &calls), 3);
	test::eq(test.array_view(), (int[]){ 1, 3, 5, 7 });
	test::eq(calls, 7);
}

fn void is_initialized()
{
	IntList test;
	
	assert(!test.is_initialized());
	test.init(mem);
	assert(test.is_initialized());
	test.free();
}

<*
 Fill the entire capacity with garbage, then empty the list, so that anything not cleared is visible.
*>
macro void dirty_capacity(list)
{
	while (list.len() < list.capacity) list.push({});
	mem::set(list.entries, 0xAA, list.byte_size());
	list.clear();
}

fn void resize_grow_zeroes()
{
	IntList test;
	test.init(mem);
	defer test.free();
	test.push_all({ 1, 2, 3 });
	test.resize(6);
	test::eq(test.len(), 6);
	test::eq(test.array_view(), (int[]){ 1, 2, 3, 0, 0, 0 });
}

fn void resize_shrink()
{
	IntList test;
	test.init(mem);
	defer test.free();
	test.push_all({ 1, 2, 3, 4, 5 });
	sz capacity = test.capacity;
	int* entries = test.entries;
	test.resize(2);
	test::eq(test.array_view(), (int[]){ 1, 2 });
	assert(test.capacity == capacity);
	assert(test.entries == entries);
}

fn void resize_same_size()
{
	IntList test;
	test.init(mem);
	defer test.free();
	test.push_all({ 1, 2, 3 });
	test.resize(3);
	test::eq(test.array_view(), (int[]){ 1, 2, 3 });
	// Also when size == capacity
	while (test.len() < test.capacity) test.push(7);
	sz capacity = test.capacity;
	test.resize(capacity);
	test::eq(test.len(), capacity);
	test::eq(test.capacity, capacity);
	test::eq(test[capacity - 1], 7);
}

fn void resize_to_zero_and_back()
{
	IntList test;
	test.init(mem);
	defer test.free();
	test.push_all({ 1, 2, 3 });
	test.resize(0);
	assert(test.is_empty());
	assert(!@ok(test.last()));
	test.resize(3);
	test::eq(test.array_view(), (int[]){ 0, 0, 0 });
}

fn void resize_shrink_then_grow_clears_old_values()
{
	IntList test;
	test.init(mem);
	defer test.free();
	test.push_all({ 1, 2, 3, 4, 5 });
	test.resize(2);
	test.resize(5);
	test::eq(test.array_view(), (int[]){ 1, 2, 0, 0, 0 });
	// The same, but having reduced the size by other means.
	test.push_all({ 6, 7 });
	test.pop()!!;
	test.remove_at(0);
	test.resize(8);
	test::eq(test.array_view(), (int[]){ 2, 0, 0, 0, 6, 0, 0, 0 });
}

fn void resize_uninitialized()
{
	IntList test;
	test.resize(0);
	test::eq(test.len(), 0);
	test.resize(20);
	test::eq(test.len(), 20);
	foreach (v : test) test::eq(v, 0);
}

fn void resize_onheap()
{
	IntList test = list::ONHEAP{int};
	defer test.free();
	test.resize(0);
	test::eq(test.len(), 0);
	test.resize(20);
	assert(test.is_initialized());
	test::eq(test.len(), 20);
	foreach (v : test) test::eq(v, 0);
}

fn void resize_after_free()
{
	IntList test;
	test.init(mem);
	defer test.free();
	test.push_all({ 1, 2, 3 });
	test.free();
	test.resize(2);
	test::eq(test.array_view(), (int[]){ 0, 0 });
}

fn void resize_zero_initial_capacity()
{
	IntList test;
	test.init(mem, 0);
	defer test.free();
	test.resize(1);
	test::eq(test.array_view(), (int[]){ 0 });
}

fn void resize_around_capacity()
{
	for (sz diff = -1; diff <= 1; diff++)
	{
		IntList test;
		test.init(mem);
		defer test.free();
		dirty_capacity(&test);
		test.push_all({ 1, 2, 3 });
		sz new_size = test.capacity + diff;
		test.resize(new_size);
		test::eq(test.len(), new_size);
		assert(test.capacity >= new_size);
		test::eq(test.array_view()[:3], (int[]){ 1, 2, 3 });
		foreach (v : test.array_view()[3..]) test::eq(v, 0);
	}
}

fn void resize_does_not_write_past_new_size()
{
	int[8] backing = { [0..7] = 0x55 };
	IntList test;
	test.init_wrapping_array(tmem, &backing);
	test.resize(2);
	// Shrinking leaves the memory alone, growing only clears the new entries.
	test.resize(5);
	test::eq(test.len(), 5);
	test::eq(backing[..], (int[]){ 0x55, 0x55, 0, 0, 0, 0x55, 0x55, 0x55 });
}

fn void resize_much_larger_than_double()
{
	IntList test;
	test.init(mem);
	defer test.free();
	test.push(42);
	test.resize(10_000);
	test::eq(test.len(), 10_000);
	assert(test.capacity >= 10_000);
	test::eq(test[0], 42);
	foreach (v : test.array_view()[1..]) test::eq(v, 0);
}

fn void resize_then_use()
{
	IntList test;
	test.init(mem);
	defer test.free();
	test.push(1);
	test.resize(3);
	test.push(4);
	test.insert_at(1, 9);
	test::eq(test.array_view(), (int[]){ 1, 9, 0, 0, 4 });
	test[2] = 5;
	test::eq(test.remove_item(0), 1);
	test::eq(test.pop()!!, 4);
	test::eq(test.array_view(), (int[]){ 1, 9, 5 });
	test.resize(4);
	test::eq(test.last()!!, 0);
	test::eq(test.byte_size(), 4 * int::size);
}

struct OddSized
{
	char[3] a;
}

fn void resize_odd_sized_elements()
{
	List{OddSized} test;
	test.init(mem);
	defer test.free();
	dirty_capacity(&test);
	test.push({ { 1, 2, 3 } });
	test.resize(7);
	test::eq(test.len(), 7);
	test::eq(test[0].a[..], (char[]){ 1, 2, 3 });
	foreach (v : test.array_view()[1..]) test::eq(v.a[..], (char[]){ 0, 0, 0 });
}

fn void resize_pointers()
{
	PtrList test;
	test.init(mem);
	defer test.free();
	dirty_capacity(&test);
	test.push(&test);
	test.resize(5);
	test::eq(test.len(), 5);
	test::eq(test.compact_count(), 1);
	test::eq(test.compact(), 4);
	assert(test[0] == &test);
}

fn void resize_overaligned()
{
	OveralignList test;
	test.init(mem);
	defer test.free();
	dirty_capacity(&test);
	test.push({ { 1, 2, 3, 4 } });
	// First within the capacity, then with a reallocation.
	foreach (new_size : (sz[]){ 5, 100 })
	{
		test.resize(new_size);
		test::eq(test.len(), new_size);
		assert((uptr)test.entries % Overalign::alignment == 0);
		assert(test[0].x == { 1, 2, 3, 4 });
		foreach (&v : test.array_view()[1..])
		{
			foreach (c : ((char*)v)[:Overalign::size]) test::eq(c, 0);
		}
	}
}

fn void resize_matches_model()
{
	IntList test;
	test.init(mem);
	defer test.free();
	int[600] expected;
	sz len;
	uint seed = 12345;
	for (int i = 1; i <= 500; i++)
	{
		seed = seed * 1664525 + 1013904223;
		sz new_size = (sz)((seed >> 16) % 600);
		test.resize(new_size);
		for (sz j = len; j < new_size; j++) expected[j] = 0;
		len = new_size;
		test::eq(test.len(), len);
		assert(test.capacity >= len);
		assert(test.array_view() == expected[:len]);
		// Leave non-zero values behind for the next round.
		foreach (j, &v : test) *v = expected[j] = i;
	}
}

module list_test;

fn bool filter(int* i)
{
	return *i >= 10;
}

fn bool select(int* i)
{
	return *i < 10;
}

int call_count;

fn bool counting_filter(int* i)
{
	call_count++;
	return (*i % 2) != 0;
}

fn bool counting_test(int* i, any calls)
{
	(*(int*)calls)++;
	return (*i % 2) != 0;
}
