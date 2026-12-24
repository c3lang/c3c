module anylist_test @test;
import std::collections::anylist;

fn void pop() => @pool()
{
	AnyList l;
	l.push(1.0);
	l.push(1);
	l.push("hello");
	assert(l.pop(String)!! == "hello");
	assert(l.pop(int)!! == 1);
	assert(l.copy_pop(tmem)!!.type == double::typeid);
}

fn void predicates() => @pool()
{
	AnyList l;
	l.push(123u);
	l.push(-1);
	l.push("abc");
	l.push(5.0);
	l.remove_using_test(fn (x, p) => x.type == p.type, &&456u);
	assert(l[0].type == int::typeid);
	assert(l.get(0, int)!! == -1);
	l.retain_if(fn (x) => x.type == double::typeid);
	assert(l.len() == 1);
	assert(l.get(0, double)!! == 5.0);
}

fn void first_last_and_get()
{
	AnyList l;
	l.init(mem);
	defer l.free();
	assert(@catch(l.first(int)) == NO_MORE_ELEMENT);
	assert(@catch(l.last(int)) == NO_MORE_ELEMENT);
	l.push(1);
	l.push(2.5);
	l.push("abc");
	test::eq(l.first(int)!!, 1);
	test::eq(l.last(String)!!, "abc");
	test::eq(l.get(1, double)!!, 2.5);
	assert(@catch(l.first(String)) == TYPE_MISMATCH);
	assert(@catch(l.last(int)) == TYPE_MISMATCH);
	assert(@catch(l.get(1, float)) == TYPE_MISMATCH);
	assert(l.first_any()!!.type == int::typeid);
	assert(l.last_any()!!.type == String::typeid);
	assert(l.get_any(1).type == double::typeid);
	test::eq(l.len(), 3);
}

fn void pop_removes_even_on_mismatch()
{
	// Uses the tracking allocator of the test runner: a leak or a double free fails the test.
	AnyList l;
	l.init(mem);
	defer l.free();
	assert(@catch(l.pop(int)) == NO_MORE_ELEMENT);
	assert(@catch(l.pop_first(int)) == NO_MORE_ELEMENT);
	l.push(1);
	l.push(2.5);
	l.push("abc");
	l.push(4);
	assert(@catch(l.pop(String)) == TYPE_MISMATCH);
	test::eq(l.len(), 3);
	assert(@catch(l.pop_first(String)) == TYPE_MISMATCH);
	test::eq(l.len(), 2);
	test::eq(l.pop_first(double)!!, 2.5);
	test::eq(l.pop(String)!!, "abc");
	assert(l.is_empty());
}
