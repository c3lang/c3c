// #opt: --use-stdlib=no
module test;

const uint CU = 5;
const int[2] CA = { 1, 2 };
const int[] CS = { 1, 2 };

fn void assign_same_type() { *&CU = 3; } // #error: You cannot assign to a constant
fn void assign_cast() { *(int*)&CU = 3; } // #error: You cannot assign to a constant
fn void assign_compound() { *(int*)&CU += 3; } // #error: You cannot assign to a constant
fn void assign_inc() { (*(int*)&CU)++; } // #error: You cannot assign to a constant
fn void assign_local_const() { const int LC = 3; *(uint*)&LC = 1; } // #error: You cannot assign to a constant
fn void assign_array_element() { *&CA[1] = 3; } // #error: You cannot assign to a constant
fn void assign_slice_ptr() { *CS.ptr = 3; } // #error: You cannot assign to a constant
fn void assign_slice_element() { *&CS[0] = 3; } // #error: You cannot assign to a constant
fn void defined_cast()
{
	$assert !$defined(*(int*)&CU = 1);
}
