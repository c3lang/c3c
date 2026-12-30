// #opt: --use-stdlib=no
module test;
fn int[2][2] get2() => {};
fn int[<2>][2] getarr() => {};

fn void addr_nested()
{
	int* p = &get2()[1][1]; // #error: use '&&' instead of '&'
}

fn void defined_addr_nested()
{
	$assert !$defined(&get2()[1][1]);
}

fn void assign_swizzle()
{
	getarr()[1].y = 3; // #error: An assignable expression
}

fn void inc_swizzle()
{
	getarr()[1].y++; // #error: An assignable expression
}

macro @set0(#x, v) { #x[0] = v; }
macro bool @can_set0(#x) => $defined(#x[0] = 1);

fn void assign_nested()
{
	get2()[1][1] = 3; // #error: An assignable expression
}

fn void assign_nested_macro()
{
	@set0(get2()[1], 3); // #error: An assignable expression
}

fn void defined_assign()
{
	int[2][2] g2;
	$assert !$defined(get2()[1][0] = 3);
	$assert !$defined(getarr()[1].y = 3);
	$assert !@can_set0(get2()[1]);
	$assert @can_set0(g2[1]);
}

fn void valid()
{
	int[2][2] g2;
	int* p = &g2[1][1];
	int[<2>][2] av;
	av[1].y = 3;
	av[1].y++;
}
