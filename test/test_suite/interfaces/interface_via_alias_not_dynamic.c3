// #opt: --use-stdlib=no
module test;

interface Parent
{
	fn int foo();
}

alias ParentAlias = Parent;

interface Child : ParentAlias {}

struct NotDynamicInherited (Child)
{
	int x;
}

fn int NotDynamicInherited.foo(&self) => 1; // #error: must be marked '@dynamic'

struct NotDynamicDirect (ParentAlias)
{
	int x;
}

fn int NotDynamicDirect.foo(&self) => 1; // #error: must be marked '@dynamic'
