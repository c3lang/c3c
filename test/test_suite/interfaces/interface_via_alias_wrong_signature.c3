// #opt: --use-stdlib=no
module test;

interface Parent
{
	fn int foo();
}

alias ParentAlias = Parent;

interface Child : ParentAlias {}

struct WrongInherited (Child)
{
	int x;
}

fn void WrongInherited.foo(&self) @dynamic {} // #error: they need to match

struct WrongDirect (ParentAlias)
{
	int x;
}

fn void WrongDirect.foo(&self) @dynamic {} // #error: they need to match
