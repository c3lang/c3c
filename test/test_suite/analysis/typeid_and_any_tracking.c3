// #opt: --warn-bugs=error
// #opt: --warn-deadcode=no
module test @export;

faultdef OOPS;
enum Kind : int (int v)
{
	ONE { 1 },
	TWO { 2 }
}
int gx;
String gs;
fn int? foo() => OOPS~;

fn void null_after_enum_description(Kind k)
{
	int* p = null;
	gs = k.description;
	*p = 1; // #error: would dereference a null pointer
}

fn void null_after_fault_description(fault f)
{
	int* p = null;
	gs = f.description;
	*p = 1; // #error: would dereference a null pointer
}

fn void null_after_any_type(any a)
{
	int* p = null;
	if (a.type == int) *p = 1; // #error: would dereference a null pointer
}

fn void null_after_typeid_kind(typeid t)
{
	int* p = null;
	if (t.kind == SIGNED_INT) gx = 1;
	*p = 1; // #error: would dereference a null pointer
}

fn void null_any()
{
	any* a = null;
	if (a.type == int) gx = 1; // #error: would dereference a null pointer
}

fn void null_enum()
{
	Kind* k = null;
	gs = k.description; // #error: would dereference a null pointer
}

fn void null_typeid()
{
	typeid* t = null;
	if (t.inner == int) gx = 1; // #error: would dereference a null pointer
}

<* doc *>
fn void param_any(any* a)
{
	if (a.type == int) gx = 1; // #error: may dereference a null pointer
}

<* doc *>
fn void param_typeid(typeid* t)
{
	gx = (int)t.size; // #error: may dereference a null pointer
}

fn void switch_on_any_type(any a)
{
	int* p = null;
	switch (a.type)
	{
		case int: p = &gx;
		case long: p = &gx;
		default: return;
	}
	*p = 1;
}

<* doc *>
fn void param_any_checked(any* a)
{
	if (a && a.type == int) gx = 1;
}

<* doc *>
fn void param_typeid_checked(typeid* t)
{
	if (!t) return;
	gx = (int)t.size;
}

fn void typeid_properties(typeid t)
{
	gx = (int)t.len + (int)t.size;
	if (t.parent == void) return;
	foreach (name : t.names) gs = name;
}

fn void zero_values()
{
	any a;
	fault f;
	if (a.type == int) gx = 1;
	gs = f.description;
}

fn int? optional_values()
{
	any a = &gx;
	int? x = foo();
	if (catch err = x)
	{
		gs = err.description;
		return 1;
	}
	return (int)a.type.size;
}

fn void unknown_length(Kind k)
{
	int[4] arr;
	int* p = null;
	gx = arr[k.description.len & 1];
	if (k.description.len) p = &gx;
	if (p) *p = 1;
}

fn void set_in_inner_expression(any a)
{
	int* p = null;
	any b;
	if ((p = &gx) && (b = a).type == int) gx = 1;
	*p = 1;
}
