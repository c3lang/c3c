// #opt: --use-stdlib=no
// #opt: --no-entry
fn int foo(int a, double b = 2) => a;
macro int @mac(int x, y, #e, $c) => x;
macro inferred(x) => x;
macro @raw(int a, ...) => 1;
macro @inf(int[*] arr, int[<*>] v) {}
macro @infv(int[*]... a) {}
struct Bar { int x; }
enum Abc : char (long val, Bar b) { ABC { 1, {} } }

fn void main()
{
	$assert $reflect(foo).returns == int;
	$assert $reflect(foo).params.len == 2;
	$assert $reflect(foo).params[1].name == "b";
	$assert $reflect(foo).params[1].type == double;
	$assert $reflect(foo).params[1].default_value == 2;
	$assert $reflect(@mac).returns == int;
	$assert $reflect(@mac).params.len == 4;
	$assert $reflect(@mac).params[0].type == int;
	$assert $reflect(@mac).params[0].alignment == int::alignment;
	$assert $reflect(@raw).params.len == 1;
	$assert !$defined($reflect(@inf).params[0].size);
	$assert !$defined($reflect(@inf).params[1].alignment);
	$assert !$defined($reflect(@infv).params[0].is_ordered);
	$assert !$defined($reflect(@infv).params[0].has_equals);
	$assert !$defined($reflect(@infv).params[0].type);
	$assert !$defined($reflect(@infv).params[0].size);
	$assert Abc::members[0].alignment == long::alignment;
	$assert Abc::members[1].alignment == Bar::alignment;
	$assert $reflect(@mac).params[1].name == "y";
	$assert !$defined($reflect(@mac).params[1].type);
	$assert !$defined($reflect(@mac).params[1].alignment);
	$assert $reflect(@mac).params[2].name == "#e";
	$assert $reflect(@mac).params[3].name == "$c";
	$assert !$defined($reflect(inferred).returns);
	$assert !$defined($reflect(@mac).cname);
	$assert $Typeof(foo)::params.len == 2;
}

fn void main2()
{
	$reflect(inferred).returns; // #error: There is no property 'returns'
}
