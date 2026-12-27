module test;
import std::atomic;

struct Foo { int a; }

<* @require $Type::kind == STRUCT : "must be a struct" *>
macro int only_struct($Type) => 1;

<* @require $n > 0 *>
macro int only_positive($n)
{
	int[$n] x;
	return x[0];
}

<* @param [&in] $p *>
macro int ref_param($p) => 1;

<* @param [&in] p *>
macro int untyped_ref_param(p) => 1;

<* @require n > 0 *>
fn int positive(int n) => n;

fn void not_evaluated()
{
	bool b = false && only_struct(Foo) == 1;
	b = false && only_positive(1) == 1;
	b = false && ref_param(null) == 1;
	b = false && untyped_ref_param(null) == 1;
	b = false && positive(-1) == 1;
	int x = true ? 1 : positive(-1);
}

fn void atomic_ordering()
{
	int x;
	bool b = false && atomic::fetch_add(&x, 1, NOT_ATOMIC) == 1; // #error: Acquire ordering is not valid
}

fn void type_contract()
{
	int x = true ? 1 : only_struct(int); // #error: must be a struct
}

fn void constant_contract()
{
	bool b = false && only_positive(-1) == 1; // #error: @require "$n > 0" violated
}

fn void evaluated_ref_param()
{
	bool b = true && ref_param(null) == 1; // #error: Passed null to a ref
}

fn void evaluated_function()
{
	bool b = true && positive(-1) == 1; // #error: @require "n > 0" violated
}
