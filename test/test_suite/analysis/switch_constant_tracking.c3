// #opt: --use-stdlib=no
// #opt: --warn-bugs=error
// #opt: --warn-deadcode=no
module test @export;

enum Kind { ONE, TWO }
int gx;

macro int on_int($n, int* p)
{
	switch ($n)
	{
		case 1: return 0;
		default: return *p;
	}
}

macro int on_range($n, int* p)
{
	switch ($n)
	{
		case 1..5: return 0;
		default: return *p;
	}
}

macro int on_enum(Kind $k, int* p)
{
	switch ($k)
	{
		case ONE: return 0;
		default: return *p;
	}
}

macro int on_type($Type, int* p)
{
	switch ($Type)
	{
		case int: return 0;
		default: return *p;
	}
}

macro int on_string(String $s, int* p)
{
	switch ($s)
	{
		case "a": return 0;
		default: return *p;
	}
}

macro int with_nextcase($n, int* p)
{
	switch ($n)
	{
		case 1: nextcase;
		case 2: return p ? *p : 0;
		default: return *p;
	}
}

fn void int_matches() { on_int(1, null); }
fn void range_matches() { on_range(3, null); }
fn void enum_matches() { on_enum(ONE, null); }
fn void type_matches() { on_type(int, null); }
fn void string_matches() { on_string("a", null); }
fn void nextcase_matches() { with_nextcase(1, null); }

fn void float_is_not_compared()
{
	int* p = null;
	switch (0.1f)
	{
		case (float)0.1: p = &gx;
		default: break;
	}
	*p = 1;
}

fn void pointer_is_not_compared()
{
	int* p = null;
	switch (&gx)
	{
		case null: *p = 1;
		case &gx: p = &gx;
		default: break;
	}
	*p = 1;
}

fn int slice_is_not_compared()
{
	switch ((int[]){ 1, 2 })
	{
		case { 1, 3 }: return 1;
		default: return 2;
	}
}

fn int empty_slice_is_not_compared()
{
	switch ((int[]){})
	{
		case {}: return 1;
		default: return 2;
	}
}

fn int array_is_not_compared()
{
	switch ((int[2]){ 1, 2 })
	{
		case { 1, 2 }: return 1;
		default: return 2;
	}
}

fn void last_condition_matches()
{
	int* p = null;
	switch (gx = 2, 3)
	{
		case 2: *p = 1;
		case 3: return;
		default: *p = 1;
	}
}

fn void int_does_not_match()
{
	int* p = null;
	switch (2)
	{
		case 1: return;
		default: *p = 1; // #error: would dereference a null pointer
	}
}

fn void int_matches_null()
{
	int* p = null;
	switch (2)
	{
		case 1: return;
		case 2: *p = 1; // #error: would dereference a null pointer
		default: return;
	}
}

fn void range_does_not_match()
{
	int* p = null;
	switch (7)
	{
		case 1..5: return;
		default: *p = 1; // #error: would dereference a null pointer
	}
}

fn void type_does_not_match()
{
	int* p = null;
	switch (float)
	{
		case int: return;
		default: *p = 1; // #error: would dereference a null pointer
	}
}

fn void string_does_not_match()
{
	int* p = null;
	switch ("b")
	{
		case "a": return;
		default: *p = 1; // #error: would dereference a null pointer
	}
}
