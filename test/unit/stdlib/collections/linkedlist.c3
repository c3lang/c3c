module linkedlist_test @test;
import std::collections::linkedlist;

alias IntList = LinkedList{int};

fn void test_is_initialized()
{
	IntList test;	
	test::@check(!test.is_initialized());
	test.init(mem);
	test::@check(test.is_initialized());
	test.free();
}

fn void test_push_front() => @pool()
{
	IntList list = linkedlist::@tnew{int}();
	list.push_front(23);
	test::eq(list.len(), 1);
	test::eq(list.first()!!, 23);
	test::eq(list.last()!!, 23);
	list.push_front(55);
	test::eq(list.len(), 2);
	test::eq(list.last()!!, 23);
	test::eq(list.first()!!, 55);

}

fn void test_push() => @pool()
{
	IntList list = linkedlist::@tnew{int}();
	list.push(23);
	test::eq(list.len(), 1);
	test::eq(list.first()!!, 23);
	test::eq(list.last()!!, 23);
	list.push(55);
	test::eq(list.len(), 2);
	test::eq(list.last()!!, 55);
	test::eq(list.first()!!, 23);
}

fn void test_get() => @pool()
{
	IntList list = linkedlist::@tnew{int}({ 23, 55, -3 });
	test::eq(list.get(2), -3);
	test::eq(list.get(1), 55);
	test::eq(list.get(0), 23);
	test::eq(list.array_view()[0], 23);
}

fn void test_insert() => @pool()
{
	IntList list = linkedlist::@tnew{int}({ -3, 55, 23 });
	list.insert_at(0, 1);
	list.insert_at(2, 11);
	list.insert_at(4, 111);
	list.insert_at(6, 1111);
	test::eq(list.get(0), 1);
	test::eq(list.get(1), -3);
	test::eq(list.get(2), 11);
	test::eq(list.get(3), 55);
	test::eq(list.get(4), 111);
	test::eq(list.get(5), 23);
	test::eq(list.get(6), 1111);
}

fn void test_set() => @pool()
{
	IntList list = linkedlist::@tnew{int}({ -3, 55, 23 });
	for (int i = 0; i < 3; i++) list.set(i, list.get(i) + 1);
	test::eq(list.get(0), -2);
	test::eq(list.get(1), 56);
	test::eq(list.get(2), 24);
}

fn void test_remove_at() => @pool()
{
	IntList list = linkedlist::@tnew{int}();
	for (int i = 0; i < 10; i++) list.push(i);
	list.remove_at(0);
	list.remove_at(1);
	list.remove_at(7);
	list.remove_at(5);
	test::eq(list.get(0), 1);
	test::eq(list.get(1), 3);
	test::eq(list.get(5), 8);
	test::eq(list.get(4), 6);
}

fn void test_remove() => @pool()
{
	IntList list = linkedlist::@tnew{int}();
	list.push(2);
	for (int i = 0; i < 10; i++) list.push(5);
	list.push(2);
	list.remove(5);
	test::eq(list.len(), 2);
}

fn void test_remove_first_match()   // no @pool
{
	IntList list;
	defer list.free();   // left this to ensure .free() remains valid and functional
	list.push_all({ 23, 55, -3 });
	test::@check(list.remove_first_match(23));
	test::eq(list.pop()!!, -3);
	test::eq(list.pop()!!, 55);
	test::@check(!list.len());

	list.push_all({ 23, 55, -3 });
	test::@check(list.remove_first_match(55));
	test::eq(list.pop()!!, -3);
	test::eq(list.pop()!!, 23);
	test::@check(!list.len());

	list.push_all({ 23, 55, -3 });
	test::@check(list.remove_first_match(-3));
	test::eq(list.pop()!!, 55);
	test::eq(list.pop()!!, 23);
	test::@check(!list.len());
}

fn void test_remove_last_match() => @pool()
{
	IntList list = linkedlist::@tnew{int}({ 23, 55, -3 });
	test::@check(list.remove_last_match(23));
	test::eq(list.pop()!!, -3);
	test::eq(list.pop()!!, 55);
	test::@check(!list.len());

	list.push_all({ 23, 55, -3 });
	test::@check(list.remove_last_match(55));
	test::eq(list.pop()!!, -3);
	test::eq(list.pop()!!, 23);
	test::@check(!list.len());

	list.push_all({ 23, 55, -3 });
	test::@check(list.remove_last_match(-3));
	test::eq(list.pop()!!, 55);
	test::eq(list.pop()!!, 23);
	test::@check(!list.len());
}

fn void test_pop() => @pool()
{
	IntList list = linkedlist::@tnew{int}({ 23, 55, -3 });
	test::eq(list.len(), 3);
	test::eq(list.first()!!, 23);
	test::eq(list.last()!!, -3);
	test::eq(list.pop()!!, -3);
	test::eq(list.len(), 2);
	test::eq(list.first()!!, 23);
	test::eq(list.last()!!, 55);
	test::eq(list.pop()!!, 55);
	test::eq(list.first()!!, 23);
	test::eq(list.last()!!, 23);
	test::eq(list.pop()!!, 23);
	test::eq(list.len(), 0);
	test::@check(@catch(list.pop()));
	test::eq(list.len(), 0);
	list.push(55);
	test::eq(list.len(), 1);
}

fn void test_remove_last() => @pool()
{
	IntList list = linkedlist::@tnew{int}({ 23, 55, -3 });
	test::eq(list.len(), 3);
	test::eq(list.first()!!, 23);
	test::eq(list.last()!!, -3);
	test::@check(@ok(list.remove_last()));
	test::eq(list.len(), 2);
	test::eq(list.first()!!, 23);
	test::eq(list.last()!!, 55);
	test::@check(@ok(list.remove_last()));
	test::eq(list.first()!!, 23);
	test::eq(list.last()!!, 23);
	test::@check(@ok(list.remove_last()));
	test::eq(list.len(), 0);
	test::@check(@catch(list.pop()));
	test::eq(list.len(), 0);
	list.push(55);
	test::eq(list.len(), 1);
}

fn void test_remove_first() => @pool()
{
	IntList list = linkedlist::@tnew{int}({ 23, 55, -3 });
	test::eq(list.len(), 3);
	test::eq(list.first()!!, 23);
	test::eq(list.last()!!, -3);
	test::@check(@ok(list.remove_first()));
	test::eq(list.len(), 2);
	test::eq(list.last()!!, -3);
	test::eq(list.first()!!, 55);
	test::@check(@ok(list.remove_first()));
	test::eq(list.last()!!, -3);
	test::eq(list.first()!!, -3);
	test::@check(@ok(list.remove_first()));
	test::eq(list.len(), 0);
	test::@check(@catch(list.remove_first()));
	test::eq(list.len(), 0);
	list.push(55);
	test::eq(list.len(), 1);
}

fn void test_push_all_ordering() => @pool()
{
	IntList l = linkedlist::@tnew{int}({ 23, 45, 66 });
	test::eq(l.array_view()[0], 23);
	test::eq(l.array_view()[1], 45);
	test::eq(l.array_view()[2], 66);

	IntList l2 = linkedlist::@tnew{int}({ 23, 45, 66 });
	l2.push_front_all({ 3, 6 });
	test::eq(l2.array_view()[0], 6);
	test::eq(l2.array_view()[1], 3);
	test::eq(l2.array_view()[2], 23);
	test::eq(l2.array_view()[3], 45);
	test::eq(l2.array_view()[4], 66);
}

fn void test_prepend_ordering() => @pool()
{
	IntList l = linkedlist::@tnew{int}({ 23, 45, 66 });
	test::eq(l.array_view()[0], 23);
	test::eq(l.array_view()[1], 45);
	test::eq(l.array_view()[2], 66);

	IntList l2 = linkedlist::@tnew{int}({ 23, 45, 66 });
	l2.prepend({ 3, 6 });
	test::eq(l2.array_view()[0], 3);
	test::eq(l2.array_view()[1], 6);
	test::eq(l2.array_view()[2], 23);
	test::eq(l2.array_view()[3], 45);
	test::eq(l2.array_view()[4], 66);
}

fn void test_index_of() => @pool()
{
	IntList list = linkedlist::@tnew{int}({ 23, 55, 55, -3 });
	test::@error(list.index_of(20), NOT_FOUND);
	test::eq(list.index_of(55)!!, 1);
	test::eq(list.rindex_of(55)!!, 2);
}

fn void test_operators() => @pool()
{
	IntList list = linkedlist::@tnew{int}({ 17, 109, 2, 8 });
	foreach (i, &e : list.array_view()) *e += 2;
	test::eq(list.array_view()[0], 19);
	test::eq(list.array_view()[1], 111);
	test::eq(list.array_view()[2], 4);
	test::eq(list.array_view()[3], 10);
}

fn void test_iterator_set() => @pool()
{
	IntList list = linkedlist::@tnew{int}({ 17, 109, 2, 8 });
	IntList expected = linkedlist::@tnew{int}({1, 2, 3, 4});
	foreach (int i, &v : list.array_view()) *v = i + 1;
	test::eq(list, expected);
}

fn void test_iterator_reverse_set() => @pool()
{
	IntList list = linkedlist::@tnew{int}({ 17, 109, 2, 8 });
	IntList pushed = linkedlist::@tnew{int}();
	IntList expected = linkedlist::@tnew{int}({8, 2, 109, 17});
	foreach_r (int i, v : list.array_view()) pushed.push(v);
	test::eq(pushed, expected);
}

fn void test_empty()
{
	IntList list;
	test::@error(list.first(), NO_MORE_ELEMENT);
	test::@error(list.last(), NO_MORE_ELEMENT);
	test::@error(list.pop(), NO_MORE_ELEMENT);
	test::@error(list.pop_first(), NO_MORE_ELEMENT);
	test::@error(list.index_of(1), NOT_FOUND);
	test::@error(list.rindex_of(1), NOT_FOUND);
	test::eq(list.remove(1), 0);
	test::@check(!list.remove_first_match(1));
	test::@check(!list.remove_last_match(1));
	test::@check(list.is_empty());
	list.free();
	foreach (v : list.array_view()) test::@check(false);
}

fn void test_remove_runs()
{
	// Uses the tracking allocator of the test runner: a leak or a double free fails the test.
	IntList list;
	list.init(mem);
	defer list.free();
	list.push_all({ 5, 5, 1, 5, 2, 5, 5, 5, 3, 5 });
	test::eq(list.remove(5), 7);
	check_links(&list, { 1, 2, 3 });
	test::eq(list.remove(5), 0);
	list.push_all({ 1, 1 });
	test::eq(list.remove(1), 3);
	check_links(&list, { 2, 3 });
	test::eq(list.remove(2), 1);
	test::eq(list.remove(3), 1);
	check_links(&list, {});
	list.push(4);
	check_links(&list, { 4 });
}

fn void test_links_after_changes()
{
	IntList list;
	list.init(mem);
	defer list.free();
	list.insert_at(0, 2);
	list.insert_at(1, 4);
	list.insert_at(1, 3);
	list.insert_at(0, 1);
	check_links(&list, { 1, 2, 3, 4 });
	list.remove_at(3);
	list.remove_at(0);
	check_links(&list, { 2, 3 });
	list.remove_last();
	list.push_front(1);
	list.push(5);
	check_links(&list, { 1, 2, 5 });
	test::eq(list.pop_first()!!, 1);
	test::@check(list.remove_last_match(2));
	check_links(&list, { 5 });
	test::eq(list.pop()!!, 5);
	check_links(&list, {});
	list.push_front(6);
	list.clear();
	check_links(&list, {});
	list.prepend({ 7, 8 });
	check_links(&list, { 7, 8 });
}

fn void test_equality() => @pool()
{
	IntList a = linkedlist::@tnew{int}({ 1, 2, 3 });
	IntList b = linkedlist::@tnew{int}({ 1, 2 });
	IntList empty;
	test::@check(a != b);
	test::@check(b != a);
	test::@check(a != empty);
	test::@check(empty == empty);
	b.push(3);
	test::@check(a == b);
	b.set(0, 9);
	test::@check(a != b);
}

// Only has `equals`, there is no `==` for structs.
struct EqualsOnly
{
	int id;
	int ignored;
}
fn bool EqualsOnly.equals(self, EqualsOnly other) => self.id == other.id;

fn void test_type_with_only_equals()
{
	LinkedList{EqualsOnly} list;
	list.init(mem);
	defer list.free();
	list.push_all({ { 1, 0 }, { 2, 0 }, { 3, 0 }, { 2, 1 }, { 1, 1 } });
	test::eq(list.index_of({ 2, 9 })!!, 1);
	test::eq(list.rindex_of({ 2, 9 })!!, 3);
	test::@error(list.index_of({ 4, 0 }), NOT_FOUND);

	LinkedList{EqualsOnly} other;
	other.init(mem);
	defer other.free();
	other.push_all({ { 1, 5 }, { 2, 5 }, { 3, 5 }, { 2, 5 }, { 1, 5 } });
	test::@check(list == other);
	other.set(4, { 7, 5 });
	test::@check(list != other);

	test::@check(list.remove_first_match({ 1, 9 }));
	test::eq(list.first()!!.id, 2);
	test::@check(list.remove_last_match({ 2, 9 }));
	test::eq(list.len(), 3);
	test::eq(list.get(0).id, 2);
	test::eq(list.get(1).id, 3);
	test::eq(list.get(2).id, 1);
	test::@check(!list.remove_last_match({ 4, 0 }));
	test::eq(list.remove({ 2, 9 }), 1);
	test::eq(list.len(), 2);
}

struct OveralignedElement @align(128)
{
	int id;
}

fn void test_overaligned_elements()
{
	LinkedList{OveralignedElement} list;
	list.init(mem);
	defer list.free();
	for (int i = 1; i <= 5; i++) list.push({ i });
	list.push_front({ 0 });
	list.insert_at(3, { 10 });
	foreach (&e : list.array_view()) test::@check((uptr)e % 128 == 0);
	list.remove_at(3);
	test::eq(list.pop()!!.id, 5);
	test::eq(list.pop_first()!!.id, 0);
	test::eq(list.len(), 4);
	for (int i = 0; i < 4; i++) test::eq(list.get(i).id, i + 1);
}

module linkedlist_test;
import std::collections::linkedlist;

fn void check_links(LinkedList{int}* list, int[] expected)
{
	test::eq(list.len(), expected.len);
	test::eq(list.is_empty(), expected.len == 0);
	sz i = 0;
	for (Node{int}* node = list._first; node; node = node.next) test::eq(node.value, expected[i++]);
	test::eq(i, expected.len);
	for (Node{int}* node = list._last; node; node = node.prev) test::eq(node.value, expected[--i]);
	test::eq(i, 0);
}
