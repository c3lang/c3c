// #opt: --warn-bugs=error
// #opt: --warn-deadcode=no
module test @export;
import std::sort, std::collections::list;

int gx;

<* @param [&in] a *>
fn sz length(int[] a) => a.len;

<* @param [&inout] a *>
fn void set_first(int[] a)
{
	if (a.len) a[0] = 1;
}

<* @param [&in] a *>
macro macro_length(a) => a.len;

<* @param [&in] p *>
fn void need(int* p) {}

fn void pass_empty()
{
	int[] a;
	length(a);
	length({});
	set_first(a);
	macro_length(a);
}

fn void pass_empty_string()
{
	String s;
	macro_length(s);
	macro_length("");
}

<* doc *>
fn void pass_param(int[] a)
{
	length(a);
	set_first(a);
	macro_length(a);
}

<* doc *>
fn int select_in_slice(int[] a) => sort::select_nth(a, 0);

fn int select_in_list()
{
	List{int} l;
	l.push(1);
	return sort::select_nth(&l, 0);
}

<* @param [&in] a *>
fn void set_in_both(int[] a)
{
	int* p = null;
	if (a.len == 0) p = &gx;
	if (a.len > 0) p = &gx;
	if (p) *p = 1;
}

<* @param [&in] a *>
fn void null_when_empty(int[] a)
{
	int* p = null;
	if (a.len == 0) *p = 1; // #error: would dereference a null pointer
}

<* @param [&in] a *>
fn void null_after_empty_returns(int[] a)
{
	int* p = null;
	if (a.len == 0) return;
	*p = 1; // #error: would dereference a null pointer
}

fn void null_pointer()
{
	int* p = null;
	need(p); // #error: This value is null, but the parameter must be non-null
}
