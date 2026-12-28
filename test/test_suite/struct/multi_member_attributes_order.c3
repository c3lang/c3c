// #opt: --use-stdlib=no
$featdef ABC;

struct Foo1
{
	int a @align(8), b @align(16); // #error: Multiple member declarations must have attributes at the end
}

struct Foo2
{
	int a, b @align(16), c; // #error: Multiple member declarations must have attributes at the end
}

struct Foo3
{
	int a @feat(ABC), b; // #error: Multiple member declarations must have attributes at the end
}

union Foo4
{
	int a @align(8), b; // #error: Multiple member declarations must have attributes at the end
}

struct Foo5
{
	int x;
	struct inner
	{
		int a @align(8), b; // #error: Multiple member declarations must have attributes at the end
	}
}

struct Foo6
{
	int a @align(8), int b; // #error: Did you accidentally use ','
}
