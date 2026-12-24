module fixedlist_test @test;
import std::collections::fixedlist;

alias IntList = FixedList{int, 10};
alias PtrList = FixedList{void*, 10};

fn void basic()
{
	IntList test;
	test.push_all({ 1, 2, 3 });
	assert(test.pop_first()!! == 1);
	assert(test.to_array(tmem) == { 2, 3 });
	test.remove_at(1);	
	assert(test.to_array(tmem) == { 2 });
}

fn void delete_contains_index()
{
	IntList test;
	test.push_all({ 1, 2 });
	assert(test.contains(1));
	assert(test.contains(2));
	assert(!test.contains(0));
	assert(!test.contains(3));
	assert(test.array_view() == (int[]){ 1, 2 });
	test.push(3);
	assert(test.array_view() == (int[]){ 1, 2, 3 });
	assert(test.contains(3));
	test[0] = 10;
	assert(test.contains(10));
	test.remove_item(10);
	assert(test.array_view() == (int[]){ 2, 3 });
	assert(!test.contains(1));
	assert(test.contains(2));
	assert(test.len() == 2);
	test.push(0);
	test.insert_at(0, 0);
	assert(test.array_view() == (int[]){ 0, 2, 3, 0 });
	assert(test.index_of(0)!! == 0);
	assert(test.rindex_of(0)!! == 3);
	test.remove_item(0);
	assert(test.len() == 2);
	assert(test.array_view() == (int[]){ 2, 3 });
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

fn void remove_unordered()
{
	IntList test;
	test.push_all({ 1, 2 });
	assert(test.array_view() == (int[]) { 1, 2 });
	test.remove_unordered_at(0);
	test::eq(test.array_view(), (int[]){ 2 });
	test.clear();
	test.push_all({ 1, 2 });
	test.remove_unordered_at(1);
	assert(test.array_view() == (int[]) { 1 });
}
fn void reverse()
{
	IntList test;
	test.reverse();
	test.push_all({ 1, 2 });
	test.push(3);
	assert(test.array_view() == (int[]) { 1, 2, 3});
	test.reverse();
	assert(test.array_view() == (int[]) { 3, 2, 1 });
	test.push(10);
	assert(test.array_view() == (int[]) { 3, 2, 1, 10 });
	test.reverse();
	assert(test.array_view() == (int[]) { 10, 1, 2, 3 });
}

fn void remove_if()
{
	IntList test;
	sz removed;

	test.push_all({ 1, 11, 2, 10, 20 });
	removed = test.remove_if(&filter);
	assert(removed == 3);
	assert(test.array_view() == (int[]){1, 2});

	test.clear();
	test.push_all({ 1, 11, 2, 10, 20 });
	removed = test.remove_if(&select);
	assert(removed == 2);
	assert(test.array_view() == (int[]){11, 10, 20});
}


fn void remove_using_test()
{
	IntList test;
	sz removed;

	test.push_all({ 1, 11, 2, 10, 20 });
	removed = test.remove_using_test(fn bool(i, ctx) => *i >= *(int*)ctx, &&10);
	assert(removed == 3);
	assert(test.array_view() == (int[]){1, 2});

	test.clear();
	test.push_all({ 1, 11, 2, 10, 20 });
	removed = test.remove_using_test(fn bool(i, ctx) => *i < *(int*)ctx, &&10);
	assert(removed == 2);
	assert(test.array_view() == (int[]){11, 10, 20});
}

fn void retain_if()
{
	IntList test;
	sz removed;

	test.push_all({ 1, 11, 2, 10, 20 });
	removed = test.retain_if(&select);
	assert(removed == 3);
	assert(test.array_view() == (int[]){1, 2});

	test.clear();
	test.push_all({ 1, 11, 2, 10, 20 });
	removed = test.retain_if(&filter);
	assert(removed == 2);
	assert(test.array_view() == (int[]){11, 10, 20});
}

fn void retain_using_test()
{
	IntList test;
	sz removed;

	test.push_all({ 1, 11, 2, 10, 20 });
	removed = test.remove_using_test(fn bool(i, ctx) => *i >= *(int*)ctx, &&10);
	assert(removed == 3);
	assert(test.array_view() == (int[]){1, 2});

	test.clear();
	test.push_all({ 1, 11, 2, 10, 20 });
	removed = test.remove_using_test(fn bool(i, ctx) => *i < *(int*)ctx, &&10);
	assert(removed == 2);
	assert(test.array_view() == (int[]){11, 10, 20});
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

fn void push_limits()
{
	IntList test;
	for (int i = 0; i < 10; i++)
	{
		assert(!test.is_full());
		test.push_try(i)!!;
	}
	assert(test.is_full());
	assert(@catch(test.push_try(10)) == mem::OUT_OF_MEMORY);
	assert(@catch(test.push_front_try(10)) == mem::OUT_OF_MEMORY);
	assert(@catch(test.insert_at_try(5, 10)) == mem::OUT_OF_MEMORY);
	test::eq(test.array_view(), (int[]){ 0, 1, 2, 3, 4, 5, 6, 7, 8, 9 });
	test::eq(test.push_all_to_limit({ 1, 2 }), 2);

	test.remove_last();
	test.remove_last();
	test::eq(test.push_all_to_limit({ 20, 21, 22, 23 }), 2);
	test::eq(test.array_view(), (int[]){ 0, 1, 2, 3, 4, 5, 6, 7, 20, 21 });

	IntList other;
	other.push_all({ 30, 31, 32 });
	test::eq(test.add_all_to_limit(&other), 3);
	test.remove_first();
	test::eq(test.add_all_to_limit(&other), 2);
	test::eq(test.array_view(), (int[]){ 1, 2, 3, 4, 5, 6, 7, 20, 21, 30 });

	// Exactly filling the list.
	test.clear();
	test.push_all({ 1, 2, 3, 4, 5, 6, 7 });
	test.add_all(&other);
	assert(test.is_full());
	test::eq(test.last()!!, 32);
}

fn void add_all_to_limit_with_itself()
{
	IntList test;
	test.push_all({ 1, 2, 3, 4, 5, 6 });
	test::eq(test.add_all_to_limit(&test), 2);
	test::eq(test.array_view(), (int[]){ 1, 2, 3, 4, 5, 6, 1, 2, 3, 4 });
}

fn void insert_at_positions()
{
	IntList test;
	test.insert_at(0, 3);
	test.insert_at(0, 1);
	test.insert_at(1, 2);
	test.insert_at(3, 5);
	test.insert_at_try(3, 4)!!;
	test.push_front(0);
	test::eq(test.array_view(), (int[]){ 0, 1, 2, 3, 4, 5 });
	// Fill it up with inserts at the front.
	while (!test.is_full()) test.push_front(9);
	test::eq(test.array_view(), (int[]){ 9, 9, 9, 9, 0, 1, 2, 3, 4, 5 });
}

fn void remove_at_ends_of_full_list()
{
	IntList test;
	test.push_all({ 0, 1, 2, 3, 4, 5, 6, 7, 8, 9 });
	test.remove_at(9);
	test.remove_at(0);
	test.remove_at(4);
	test::eq(test.array_view(), (int[]){ 1, 2, 3, 4, 6, 7, 8 });
	test::eq(test.pop()!!, 8);
	while (test.len()) test.remove_at(0);
	assert(test.is_empty());
}

fn void empty_list()
{
	IntList test;
	int calls;
	assert(@catch(test.pop()) == NO_MORE_ELEMENT);
	assert(@catch(test.pop_first()) == NO_MORE_ELEMENT);
	assert(@catch(test.first()) == NO_MORE_ELEMENT);
	assert(@catch(test.last()) == NO_MORE_ELEMENT);
	assert(@catch(test.remove_first()) == NO_MORE_ELEMENT);
	assert(@catch(test.remove_last()) == NO_MORE_ELEMENT);
	assert(@catch(test.index_of(0)) == NOT_FOUND);
	assert(@catch(test.rindex_of(0)) == NOT_FOUND);
	test::eq(test.remove_item(0), 0);
	test::eq(test.remove_if(&filter), 0);
	test::eq(test.remove_using_test(&counting_test, &calls), 0);
	test::eq(calls, 0);
	test::eq(test.byte_size(), 0);
	test::eq(test.to_tarray().len, 0);
}

fn void remove_items()
{
	IntList test;
	test.push_all({ 1, 2, 3, 2, 1, 2 });
	assert(test.remove_first_item(2));
	test::eq(test.array_view(), (int[]){ 1, 3, 2, 1, 2 });
	assert(test.remove_last_item(1));
	test::eq(test.array_view(), (int[]){ 1, 3, 2, 2 });
	assert(!test.remove_first_item(9));
	assert(!test.remove_last_item(9));
	test::eq(test.remove_item(2), 2);
	test::eq(test.array_view(), (int[]){ 1, 3 });

	IntList other;
	test.remove_all_from(&other);
	test::eq(test.len(), 2);
	test.push_all({ 4, 5, 3 });
	other.push_all({ 3, 4 });
	test.remove_all_from(&other);
	test::eq(test.array_view(), (int[]){ 1, 5 });
}

fn void equality_ignores_removed_elements()
{
	IntList a;
	IntList b;
	assert(a.equals(b));
	a.push_all({ 1, 2, 3 });
	b.push_all({ 1, 2 });
	assert(!a.equals(b));
	a.pop()!!;
	// The removed 3 is still in the storage.
	assert(a.equals(b));
	b.set(1, 7);
	assert(!a.equals(b));
}

struct Overalign
{
	float[<4>] x @align(128);
}

fn void overaligned_to_array()
{
	FixedList{Overalign, 4} test;
	for (int i = 0; i < 4; i++) test.push({ (float[<4>])i });
	Overalign[] copy = test.to_aligned_array(mem);
	defer alloc::free_aligned(mem, copy);
	test::eq(copy.len, 4);
	assert((uptr)copy.ptr % Overalign::alignment == 0);
	foreach (i, v : copy) test::eq(v.x[0], (float)i);
}

module fixedlist_test;

fn bool filter(int* i)
{
	return *i >= 10;
}

fn bool select(int* i)
{
	return *i < 10;
}

fn bool counting_test(int* i, any calls)
{
	(*(int*)calls)++;
	return (*i % 2) != 0;
}
