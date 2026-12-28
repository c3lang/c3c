// #opt: --use-stdlib=no
module test;

interface Parent
{
	fn int foo();
}

alias ParentAlias = Parent;

interface Child : ParentAlias {}

struct MissingInherited (Child) // #error: was not fully implemented
{
	int x;
}

struct MissingDirect (ParentAlias) // #error: was not fully implemented
{
	int x;
}
