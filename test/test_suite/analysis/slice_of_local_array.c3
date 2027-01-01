// #safe: yes
// #opt: --use-stdlib=no
// #opt: --no-entry
// #opt: --warn-bugs=error
// Issue #3805
module test @export;

int[] global;

fn int[] through_variable()
{
	int[3] a = { 1, 2, 3 };
	int[] s = a[..];
	return s; // #error: will be invalid once the function returns
}

fn int[] through_assignment()
{
	int[3] a;
	int[] s;
	s = a[0..1];
	return s; // #error: will be invalid once the function returns
}

fn int[] nested_array()
{
	int[3][2] a;
	return a[1][..]; // #error: will be invalid once the function returns
}

fn void stored_in_global()
{
	int[3] a;
	global = a[..]; // #error: The address of a local variable is stored
}

fn int[] ok_reassigned(int[] other)
{
	int[3] a;
	int[] s = a[..];
	s = other;
	return s;
}

fn int[] ok_reassigned_in_branch(int[] other, bool b)
{
	int[3] a;
	int[] s = a[..];
	if (b)
	{
		s = other;
		return s;
	}
	return other;
}

fn void ok_global_reset(int[] other)
{
	int[3] a;
	global = a[..];
	global = other;
}

fn int[2] ok_copy()
{
	int[3] a;
	int[2] b = a[0:2];
	return b;
}
