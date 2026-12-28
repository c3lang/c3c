// #opt: --warn-bugs=error
// #opt: --warn-deadcode=no
module test @export;
import std::io;

struct Foo
{
	int x;
	Foo* next;
}

<* @param [in] f *>
fn int read(Foo* f) => f ? f.x : 0;

<* @param [&drop] f *>
fn void close(Foo* f) => free(f);

<* @param [drop] f *>
fn void? try_close(Foo* f)
{
	if (!f) return io::EOF~;
	free(f);
}

fn int unannotated(Foo* f) => 0;

<* @param [drop] f *>
macro @close(Foo* f) => free(f);

<* @param [drop] f *>
macro @close_then(Foo* f; @body)
{
	free(f);
	@body();
}

interface Closer
{
	<* @param [&drop] ptr *>
	fn void close_ptr(void* ptr);
}

fn void access(Foo* f)
{
	free(f);
	f.x = 1; // #error: This access would dereference a dropped pointer
	f.x = 2;
}

fn void deref(int* p)
{
	free(p);
	*p = 1; // #error: This would dereference a dropped pointer
}

fn void index(int* p)
{
	free(p);
	p[1] = 1; // #error: This would dereference a dropped pointer
}

fn void slice(int[] s)
{
	free(s);
	s[0] = 1; // #error: This would dereference a dropped pointer
}

fn void slice_ptr(int[] s)
{
	free(s.ptr);
	s[0] = 1; // #error: This would dereference a dropped pointer
}

fn void foreach_slice(int[] s)
{
	free(s);
	foreach (x : s) unannotated(null); // #error: This would dereference a dropped pointer
}

fn void drop_twice(Foo* f)
{
	free(f);
	free(f); // #error: This pointer has already been dropped
}

fn int pass_as_in(Foo* f)
{
	free(f);
	return read(f); // #error: This pointer has already been dropped
}

fn Foo* returned(Foo* f)
{
	free(f);
	return f; // #error: The returned pointer has already been dropped
}

fn Foo* dropped_by_defer(Foo* f)
{
	defer free(f);
	return f; // #error: The returned pointer has already been dropped
}

fn void copy(Foo* f)
{
	free(f);
	Foo* g = f;
	g.x = 1; // #error: This access would dereference a dropped pointer
}

fn void macro_drop(Foo* f)
{
	@close(f);
	close(f); // #error: This pointer has already been dropped
}

fn void interface_drop(Closer c, Foo* f)
{
	c.close_ptr(f);
	f.x = 1; // #error: This access would dereference a dropped pointer
}

fn void null_check_after_drop(Foo* f)
{
	free(f);
	if (f) f.x = 1; // #error: This access would dereference a dropped pointer
}

fn void all_paths_drop(Foo* f, bool b)
{
	if (b)
	{
		free(f);
	}
	else
	{
		close(f);
	}
	f.x = 1; // #error: This access would dereference a dropped pointer
}

fn void old_pointer_after_realloc(int* p)
{
	int* q = realloc(p, 8);
	q[0] = 1;
	p[0] = 1; // #error: This would dereference a dropped pointer
}

fn void? after_rethrow(Foo* f)
{
	try_close(f)!;
	f.x = 1; // #error: This access would dereference a dropped pointer
}

fn Foo* dropped_on_one_path(Foo* f, bool b)
{
	if (b) free(f);
	return f;
}

fn void replaced(Foo* f, Foo* g)
{
	free(f);
	f = g;
	f.x = 1;
}

fn void replaced_in_macro_body(Foo* f, Foo* g)
{
	@close_then(f)
	{
		f = g;
	};
	f.x = 1;
}

fn Foo* null_is_not_dropped(Foo* f)
{
	free(f);
	f = null;
	free(f);
	return f;
}

fn sz length_after_drop(int[] s)
{
	free(s);
	return s.len;
}

fn uptr address_after_drop(Foo* f)
{
	free(f);
	return (uptr)f;
}

fn bool compare_after_drop(Foo* f, Foo* g)
{
	free(f);
	return f == g;
}

fn int unannotated_after_drop(Foo* f)
{
	free(f);
	return unannotated(f);
}

fn void failed_drop(Foo* f)
{
	if (catch try_close(f)) f.x = 1;
}

fn void*? failed_realloc(int* p)
{
	void*? q = alloc::realloc_try(mem, p, 8);
	if (catch err = q)
	{
		p[0] = 1;
		free(p);
		return err~;
	}
	return q;
}

fn void free_list(Foo* f)
{
	while (f)
	{
		Foo* next = f.next;
		free(f);
		f = next;
	}
}

fn Foo* dropped_on_failure(Foo* f)
{
	defer catch free(f);
	return f;
}

fn int value_read_before_defer(int* p)
{
	defer free(p);
	return *p;
}

<* @param [drop] ptrs *>
fn void close_all(int count, int*... ptrs) {}

fn void vararg_drop(int* p)
{
	close_all(0);
	close_all(1, p);
}

<* @param [drop] ptr *>
fn void free_with_len(int* ptr, sz len) => free(ptr);

<* @param [drop] ptr *>
macro @free_then(int* ptr; @body)
{
	free(ptr);
	@body();
}

fn int slice_replaced_by_later_argument(int[] s, int[] t)
{
	free_with_len(s.ptr, (s = t).len);
	return s[0];
}

fn int slice_replaced_in_macro_body(int[] s, int[] t)
{
	@free_then(s.ptr)
	{
		s = t;
	};
	return s[0];
}

fn int* defer_drops_other_pointer(int* p, int* q)
{
	defer
	{
		p = q;
		free(p);
	}
	return p;
}
