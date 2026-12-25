module gen <Type>;

interface GenParent
{
	fn Type value();
}

module test;
import gen;

interface Parent
{
	fn int foo();
}

alias ParentAlias = Parent;
alias GenParentInt = GenParent{int};

interface Child : ParentAlias
{
	fn int bar();
}

interface GenChild : GenParentInt
{
	fn int baz();
}

interface GrandChild : Child {}

fn int call_child(Child c) => c.foo() + c.bar();
fn int call_gen_child(GenChild c) => c.value() + c.baz();
fn int call_grandchild(GrandChild c) => c.foo() + c.bar();
