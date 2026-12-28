// #opt: --use-stdlib=no
// #opt: --no-entry
struct Bar { int x; double y; }
enum Abc : char (long val, Bar b) { ABC { 1, { 2, 3.0 } } }

fn void main()
{
	$assert Abc::members[0].alignment == long::alignment;
	$assert Abc::members[1].alignment == Bar::alignment;
	$assert !$defined(Abc::members[0].offset);
	$assert !$defined(Abc::members[0].default_value);
	$assert Abc::members[1].members.len == 2;
	$assert !$defined(Abc::members[1].members[1].offset);
	$assert Abc::members[1].members[1].alignment == double::alignment;
}
