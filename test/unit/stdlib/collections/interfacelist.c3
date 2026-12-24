module interfacelist_test @test;
import std::collections::interfacelist;
interface Test
{
	fn int test();
}

alias TestL = InterfaceList {Test};

struct Test1 (Test)
{
	int a;
}
fn int Test1.test(&self) @dynamic => self.a;

struct Test2 (Test)
{
	String b;
}
fn int Test2.test(&self) @dynamic => (int)self.b.len;


fn void initialized() => @pool()
{
	TestL l;
	assert(!l.is_initialized());
	l.tinit();
	assert(l.is_initialized());
}

fn void basic_interation() => @pool()
{
	TestL l;
	l.push((Test1){1});
	l.push((Test1){1234});
	assert(to_ints(l) == {1, 1234});
	assert(l.pop_retained().test()!! == 1234);
	l.push((Test1){56789});
	assert(to_ints(l) == {1, 56789});
	l.set(2, (Test2){"abc"});
	assert(to_ints(l) == {1, 56789, 3});
}

fn void remove_at() => @pool()
{
	TestL l;
	for (int i = 0; i < 5; i++)
	{
		l.push((Test1){i});
	}
	assert(to_ints(l) == {0, 1, 2, 3, 4});
	l.remove_at(1);
	assert(to_ints(l) == {0, 2, 3, 4});
	l.remove_at(3);
	assert(to_ints(l) == {0, 2, 3});
}

fn void remove_with_predicate() => @pool()
{
	TestL l;
	l.push((Test1){1});
	l.push((Test1){1234});
	l.push((Test2){"wefhewoifw"});
	l.push((Test1){-1290987});
	l.push((Test2){"abc"});
	assert(to_ints(l) == {1, 1234, 10, -1290987, 3});
	l.remove_if(fn (val) => val.test() < 5);
	assert(to_ints(l) == {1234, 10});
	l.remove_if(fn (val) => val.type == Test2::typeid);
	assert(to_ints(l) == {1234});
}

fn void retain_with_predicate() => @pool()
{
	TestL l;
	l.push((Test1){1234});
	l.push((Test1){2345});
	l.push((Test1){3456});
	l.push((Test2){"abc"});
	l.push((Test2){"defg"});
	assert(to_ints(l) == {1234, 2345, 3456, 3, 4});
	l.retain_if(fn (val) => val.test() % 2 == 0);
	assert(to_ints(l) == {1234, 3456, 4});
}

fn void remove_with_test() => @pool()
{
	TestL l;
	l.push((Test1){532});
	l.push((Test2){"hello"});
	l.push((Test2){"abcdef"});
	l.push((Test1){765});
	assert(to_ints(l) == {532, 5, 6, 765});
	l.remove_using_test(fn (x, p) => x.type == p.type, &&(Test1){});
	assert(to_ints(l) == {5, 6});
	l.remove_using_test(fn (x, p) => x.test() == p.test(), &&(Test2){"abcdef"});
	assert(to_ints(l) == {5});
}

fn void retain_with_test() => @pool()
{
	TestL l;
	l.push((Test1){345});
	l.push((Test1){3535});
	l.push((Test1){7654});
	l.push((Test2){"abdef"});
	l.push((Test1){6432});
	l.push((Test1){585868});
	assert(to_ints(l) == {345, 3535, 7654, 5, 6432, 585868});
	l.retain_using_test(fn (x, p) => x.test() < p.test(), &&(Test1){1000});
	assert(to_ints(l) == {345, 5});
	l.retain_using_test(fn (x, p) => x.type == p.type && x.test() == p.test(), &&(Test1){0});
	assert(to_ints(l) == {});
}

fn void remove_if_tests_each_element_once() => @pool()
{
	TestL l;
	for (int i = 1; i <= 7; i++) l.push((Test1){i});
	call_count = 0;
	sz removed = l.remove_if(&counting_odd);
	assert(removed == 4);
	assert(to_ints(l) == {2, 4, 6});
	assert(call_count == 7);
}

fn void retain_if_tests_each_element_once() => @pool()
{
	TestL l;
	for (int i = 1; i <= 7; i++) l.push((Test1){i});
	call_count = 0;
	sz removed = l.retain_if(&counting_odd);
	assert(removed == 3);
	assert(to_ints(l) == {1, 3, 5, 7});
	assert(call_count == 7);
}

fn void remove_if_mixed_runs() => @pool()
{
	// Leading run, interior runs of different lengths and a trailing run of removals.
	TestL l;
	foreach (int v : { 1, 3, 5, 2, 4, 7, 9, 6, 11, 13, 8, 15, 17 }) l.push((Test1){v});
	call_count = 0;
	sz removed = l.remove_if(&counting_odd);
	assert(removed == 9);
	assert(to_ints(l) == {2, 4, 6, 8});
	assert(call_count == 13);
}

fn void remove_if_and_retain_if_edge_cases() => @pool()
{
	TestL l;
	// Empty list
	call_count = 0;
	assert(l.remove_if(&counting_odd) == 0);
	assert(l.retain_if(&counting_odd) == 0);
	assert(call_count == 0);
	assert(l.len() == 0);

	// Nothing to remove
	foreach (int v : { 2, 4, 6 }) l.push((Test1){v});
	call_count = 0;
	assert(l.remove_if(&counting_odd) == 0);
	assert(to_ints(l) == {2, 4, 6});
	assert(call_count == 3);

	// Remove everything
	call_count = 0;
	assert(l.retain_if(&counting_odd) == 3);
	assert(l.len() == 0);
	assert(call_count == 3);

	// Retain everything
	foreach (int v : { 1, 3, 5 }) l.push((Test1){v});
	call_count = 0;
	assert(l.retain_if(&counting_odd) == 0);
	assert(to_ints(l) == {1, 3, 5});
	assert(call_count == 3);
}

fn void pop_first_retained_does_not_free()
{
	TestL l;
	l.init(mem);
	defer l.free();
	assert(@catch(l.pop_first_retained()) == NO_MORE_ELEMENT);
	for (int i = 1; i <= 4; i++) l.push((Test1){i});
	// The popped elements are ours, so they must be valid until we free them.
	Test first = l.pop_first_retained()!!;
	Test second = l.pop_first_retained()!!;
	assert(l.len() == 2);
	assert(l[0].test() == 3);
	assert(l[1].test() == 4);
	assert(first.test() == 1);
	assert(second.test() == 2);
	l.free_element(first);
	l.free_element(second);
	// Down to an empty list, then use it again.
	for (int i = 3; i <= 4; i++)
	{
		Test last = l.pop_first_retained()!!;
		assert(last.test() == i);
		l.free_element(last);
	}
	assert(l.is_empty());
	assert(@catch(l.pop_first_retained()) == NO_MORE_ELEMENT);
	l.push((Test1){5});
	assert(l.len() == 1);
	assert(l[0].test() == 5);
}

fn void remove_if_frees_removed_elements() => @pool()
{
	// The list owns copies of its elements: removed ones must be freed exactly once, kept ones not at all.
	TrackingAllocator tracker;
	tracker.init(tmem);
	defer tracker.free();
	TestL l;
	l.init(&tracker);
	foreach (int v : { 1, 2, 3, 4, 5, 6, 7, 8 }) l.push((Test1){v});
	assert(tracker.allocation_count() == 9); // 8 elements + the backing array
	sz removed = l.remove_if(&counting_odd);
	assert(removed == 4);
	assert(to_ints(l) == {2, 4, 6, 8});
	assert(tracker.allocation_count() == 5); // 4 elements + the backing array
	l.free();
	assert(tracker.allocation_count() == 0);
}

fn void retain_if_frees_removed_elements() => @pool()
{
	TrackingAllocator tracker;
	tracker.init(tmem);
	defer tracker.free();
	TestL l;
	l.init(&tracker);
	foreach (int v : { 1, 2, 3, 4, 5, 6, 7, 8 }) l.push((Test1){v});
	assert(tracker.allocation_count() == 9);
	sz removed = l.retain_if(&counting_odd);
	assert(removed == 4);
	assert(to_ints(l) == {1, 3, 5, 7});
	assert(tracker.allocation_count() == 5);
	l.free();
	assert(tracker.allocation_count() == 0);
}

fn void remove_using_test_calls_filter_once() => @pool()
{
	TestL l;
	for (int i = 1; i <= 7; i++) l.push((Test1){i});
	call_count = 0;
	assert(l.remove_using_test(&counting_odd_test, &&(Test1){}) == 4);
	assert(to_ints(l) == {2, 4, 6});
	test::eq(call_count, 7);
}

fn void retain_using_test_calls_filter_once() => @pool()
{
	TestL l;
	for (int i = 1; i <= 7; i++) l.push((Test1){i});
	call_count = 0;
	assert(l.retain_using_test(&counting_odd_test, &&(Test1){}) == 3);
	assert(to_ints(l) == {1, 3, 5, 7});
	test::eq(call_count, 7);
}

fn void filters_may_read_the_list()
{
	TestL l;
	l.init(mem);
	defer l.free();
	filtered_list = &l;
	defer filtered_list = null;

	// Both 5s are duplicates, but the second only if the first is still in the list.
	push_ints(&l, { 5, 6, 5 });
	test::eq(l.remove_if(&is_duplicate), 2);
	test::eq(l.len(), 1);
	test::eq(l[0].test(), 6);

	l.clear();
	push_ints(&l, { 5, 6, 5 });
	test::eq(l.retain_if(fn (x) => !is_duplicate(x)), 2);
	test::eq(l.len(), 1);
	test::eq(l[0].test(), 6);
}

fn void add_all_copies_elements()
{
	TestL a;
	TestL b;
	a.init(mem);
	defer a.free();
	b.init(mem);
	b.push((Test1){1});
	b.push((Test2){"abc"});
	a.add_all(&b);
	a.add_all(&b);
	assert(b.len() == 2);
	// The elements are clones, so they outlive the other list.
	b.free();
	a.add_all(&b);
	@pool()
	{
		assert(to_ints(a) == {1, 3, 1, 3});
	};
}

fn void add_all_reserves_room_for_both()
{
	// The list lives in its own buffer, so that writing past the end stays inside of it.
	char[4096] buffer;
	ArenaAllocator arena;
	arena.init(&buffer);
	TestL a;
	a.init(&arena, 16);
	TestL b;
	b.init(mem);
	defer b.free();
	for (int i = 0; i < 16; i++)
	{
		a.push((Test1){i});
		b.push((Test1){16 + i});
	}
	a.add_all(&b);
	test::eq(a.len(), 32);
	test::ge(a.capacity, 32);
	for (int i = 0; i < 32; i++) test::eq(a[i].test(), i);
}

fn void insert_at_and_push_front()
{
	TestL l;
	l.init(mem);
	defer l.free();
	l.push_front((Test1){3});
	l.push_front((Test1){1});
	l.insert_at(1, (Test2){"ab"});
	l.insert_at(3, (Test1){4});
	@pool()
	{
		assert(to_ints(l) == {1, 2, 3, 4});
	};
	// Insert in the middle across several capacity growths.
	while (l.len() < 100) l.insert_at(2, (Test1){(int)l.len()});
	test::eq(l[0].test(), 1);
	test::eq(l[1].test(), 2);
	for (int i = 2; i < 98; i++) test::eq(l[i].test(), 101 - i);
	test::eq(l[98].test(), 3);
	test::eq(l[99].test(), 4);
}

fn void push_growth_and_free()
{
	TestL l;
	l.init(mem, 1);
	for (int i = 0; i < 100; i++) l.push((Test1){i});
	test::eq(l.len(), 100);
	for (int i = 0; i < 100; i++) test::eq(l[i].test(), i);
	l.clear();
	assert(l.is_empty());
	l.push((Test1){7});
	test::eq(l[0].test(), 7);
	l.free();
	assert(l.is_empty());
	// Freeing twice is fine, and so is using it again.
	l.free();
	l.push((Test1){8});
	test::eq(l[0].test(), 8);
	l.free();
}

fn void copy_pops()
{
	TestL l;
	l.init(mem);
	defer l.free();
	assert(@catch(l.copy_pop(mem)) == NO_MORE_ELEMENT);
	assert(@catch(l.copy_pop_first(mem)) == NO_MORE_ELEMENT);
	assert(@catch(l.pop_retained()) == NO_MORE_ELEMENT);
	for (int i = 1; i <= 5; i++) l.push((Test1){i});
	Test last = l.copy_pop(mem)!!;
	defer alloc::free(mem, last.ptr);
	Test first = l.copy_pop_first(mem)!!;
	defer alloc::free(mem, first.ptr);
	Test retained = l.pop_retained()!!;
	defer l.free_element(retained);
	test::eq(l.len(), 2);
	test::eq(last.test(), 5);
	test::eq(first.test(), 1);
	test::eq(retained.test(), 4);
	test::eq(l.first()!!.test(), 2);
	test::eq(l.last()!!.test(), 3);
	@pool()
	{
		test::eq(l.tcopy_pop_first()!!.test(), 2);
		test::eq(l.tcopy_pop()!!.test(), 3);
	};
	assert(l.is_empty());
}

fn void reverse_swap_set_and_remove_ends()
{
	TestL l;
	l.init(mem);
	defer l.free();
	l.reverse();
	for (int i = 1; i <= 5; i++) l.push((Test1){i});
	l.reverse();
	@pool()
	{
		assert(to_ints(l) == {5, 4, 3, 2, 1});
		l.swap(0, 4);
		l.set(2, (Test2){"abcdefg"});
		assert(to_ints(l) == {1, 4, 7, 2, 5});
		l.remove_first();
		l.remove_last();
		assert(to_ints(l) == {4, 7, 2});
		l.reverse();
		assert(to_ints(l) == {2, 7, 4});
	};
}

module interfacelist_test;

int call_count;

TestL* filtered_list;

fn bool is_duplicate(Test x)
{
	int count;
	foreach (e : filtered_list.array_view())
	{
		if (e.test() == x.test()) count++;
	}
	return count > 1;
}

fn void push_ints(TestL* l, int[] values)
{
	foreach (v : values) l.push((Test1){v});
}

fn bool counting_odd(Test x)
{
	call_count++;
	return x.test() % 2 != 0;
}

fn bool counting_odd_test(Test x, Test context) => counting_odd(x);

fn int[] to_ints(TestL l) => @map(tmem, l.array_view(), fn int(Test x) => x.test());

import std::core::array @public;
macro @map(Allocator alloc, array, operation)
{
	var res = alloc::alloc_array(alloc, $Typeof(operation)::returns, lengthof(array));
	foreach (i, val : array) res[i] = operation(val);
	return res;
}
