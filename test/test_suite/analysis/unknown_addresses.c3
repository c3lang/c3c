// #opt: --use-stdlib=no
// #opt: --warn-deadcode=no
// #opt: --warn-bugs=error
// #safe: yes
module test @export;

interface Speaker
{
	fn void speak();
	fn void other() @optional;
}

struct Foo
{
	int x;
	int y;
	int[3] z;
}

extern int weak_link @weaklink;
extern Foo weak_link_struct @weaklink;
extern int[4] weak_link_array @weaklink;
extern fn void weak_link_fn() @weaklink;
extern int regular_extern;
extern fn void regular_extern_fn();
extern fn void weak_link_and_weak_fn() @weaklink @weak;
int weak_global @weak;
fn void weak_fn() @weak {}
alias weak_link_alias = weak_link_fn;
void* global;

fn void ok_method(Speaker t)
{
	assert(&t.speak == null);
}

fn void ok_optional_method(Speaker t)
{
	if (&t.other) t.other();
	assert(!&t.other);
}

fn void ok_method_in_variable(Speaker t)
{
	void* p = (void*)&t.other;
	assert(p == null);
}

fn void ok_method_through_pointer(Speaker* t)
{
	assert(&t.other == null);
}

fn void* ok_method_is_not_on_the_stack(Speaker t)
{
	void* p = (void*)&t.other;
	return p;
}

fn void ok_method_does_not_escape(Speaker t)
{
	global = (void*)&t.other;
}

fn void method_missing(Speaker t)
{
	int* p = null;
	if (&t.other == null) *p = 1; // #error: This would dereference a null pointer
}

fn void method_found(Speaker t)
{
	int* p = null;
	if (&t.other) *p = 1; // #error: This would dereference a null pointer
}

fn void member_is_never_null()
{
	Foo f;
	assert(&f.x == null); // #error: This assertion is always false
}

fn void ok_weak_link()
{
	assert(&weak_link == null);
}

fn void ok_weak_link_member()
{
	assert(&weak_link_struct.y == null);
}

fn void ok_weak_link_element()
{
	assert(&weak_link_array[1] == null);
}

fn void ok_weak_link_fn()
{
	assert(&weak_link_fn == null);
}

fn void ok_weak_link_and_weak_fn()
{
	assert(&weak_link_and_weak_fn == null);
}

fn void ok_weak_link_alias()
{
	assert(&weak_link_alias == null);
}

fn void ok_weak_link_in_variable()
{
	int* p = &weak_link;
	assert(p == null);
}

fn void weak_link_missing()
{
	int* p = null;
	if (&weak_link_fn == null) *p = 1; // #error: This would dereference a null pointer
}

fn void regular_extern_is_never_null()
{
	assert(&regular_extern == null); // #error: This assertion is always false
}

fn void regular_extern_fn_is_never_null()
{
	assert(&regular_extern_fn == null); // #error: This assertion is always false
}

fn void weak_is_never_null()
{
	assert(&weak_global == null); // #error: This assertion is always false
}

fn void weak_fn_is_never_null()
{
	assert(&weak_fn == null); // #error: This assertion is always false
}
