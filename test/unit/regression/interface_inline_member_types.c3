module interface_inline_member_types;
import std;

interface Named
{
	fn int name_id();
}

interface Full : Named
{
	fn int extra();
}

// Builtin
fn int int.name_id(&self) @dynamic => *self + 1000;

struct WithInt (Full)
{
	inline int a;
	int b;
}
fn int WithInt.extra(&self) @dynamic => self.b;

// Constdef with its own method
constdef Direct : int
{
	ONE = 1,
	TWO = 2,
}
fn int Direct.name_id(&self) @dynamic => (int)*self + 2000;

struct WithConstdef (Full)
{
	inline Direct a;
	int b;
}
fn int WithConstdef.extra(&self) @dynamic => self.b;

// Constdef passing on to int
constdef Through : inline int
{
	FIVE = 5,
}

struct WithInlineConstdef (Full)
{
	inline Through a;
	int b;
}
fn int WithInlineConstdef.extra(&self) @dynamic => self.b;

// Typedef with its own method
typedef Own = int;
fn int Own.name_id(&self) @dynamic => (int)*self + 3000;

struct WithTypedef (Full)
{
	inline Own a;
	int b;
}
fn int WithTypedef.extra(&self) @dynamic => self.b;

// The typedef itself implements the interface
typedef InlineInt (Full) = inline int;
fn int InlineInt.extra(&self) @dynamic => 7;

// Chain: struct -> struct -> typedef -> typedef -> constdef -> int, none but int has the method
typedef Link1 = inline Through;
typedef Link2 = inline Link1;
struct Link3
{
	inline Link2 a;
}
struct Chain (Full)
{
	inline Link3 a;
	int b;
}
fn int Chain.extra(&self) @dynamic => self.b;

// Chain where a middle link overrides the innermost
typedef Mid = inline Through;
fn int Mid.name_id(&self) @dynamic => 4000;
struct MidHolder
{
	inline Mid a;
}
struct MidChain (Full)
{
	inline MidHolder a;
	int b;
}
fn int MidChain.extra(&self) @dynamic => self.b;

macro check(value, int id, int extra)
{
	Full full = &value;
	test::eq(full.name_id(), id);
	test::eq(full.extra(), extra);
	Named named = &value;
	test::eq(named.name_id(), id);
}

fn void inline_int() @test
{
	WithInt x = { 1, 2 };
	check(x, 1001, 2);
}

fn void inline_constdef() @test
{
	WithConstdef x = { TWO, 3 };
	check(x, 2002, 3);
}

fn void inline_constdef_to_int() @test
{
	WithInlineConstdef x = { FIVE, 4 };
	check(x, 1005, 4);
}

fn void inline_typedef() @test
{
	WithTypedef x = { (Own)6, 5 };
	check(x, 3006, 5);
}

fn void typedef_inline_int() @test
{
	InlineInt x = (InlineInt)8;
	check(x, 1008, 7);
}

fn void long_chain() @test
{
	Chain x;
	x.a.a = (Link2)(Link1)Through.FIVE;
	x.b = 6;
	check(x, 1005, 6);
}

fn void chain_middle_overrides() @test
{
	MidChain x;
	x.b = 9;
	check(x, 4000, 9);
}
