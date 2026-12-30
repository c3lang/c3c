// #opt: --use-stdlib=no
union Foo
{
	int[<*>] x; // #error:  Inferred vector types can only
}
