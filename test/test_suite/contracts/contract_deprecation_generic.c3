// #opt: --use-stdlib=no
// #opt: --no-entry
<* @deprecated *>
module foo <Type>;
struct Foo { Type a; }
<* @deprecated "use Foo" *>
alias FooAlias = Foo{Type};

module foo <.Foo>;
<* @deprecated "use Foo" *>
struct Extension { Type a; }

module test;
import foo;

<* @deprecated "use int" *>
alias Same <Type> = Type;

int glob;
<* @deprecated "use glob" *>
alias glob_alias <Type> = glob;

<*
 @deprecated "use Foo"
 @require Type::size > 1
*>
struct Bar <Type> { Type a; }

<* @deprecated "use nothing" *>
alias Callback = fn void(int);

<* @deprecated "use nothing" *>
alias GenericCallback <Type> = fn void(Type);

<* @deprecated "use glob" *>
int glob1, glob2;

<* @deprecated "use C" *>
faultdef FAULT_A, FAULT_B;

fn void main()
{
	Foo{int} foo;
	FooAlias{int} foo_alias; // #warning: is deprecated: use Foo
	Extension{int} ext; // #warning: is deprecated: use Foo
	Same{int} same; // #warning: is deprecated: use int
	int value = glob_alias{int};
	Bar{int} bar; // #warning: is deprecated: use Foo
	Callback callback; // #warning: is deprecated: use nothing
	GenericCallback{int} generic_callback; // #warning: is deprecated: use nothing
	glob1 = 1; // #warning: is deprecated: use glob
	glob2 = 1; // #warning: is deprecated: use glob
	fault fault_a = FAULT_A; // #warning: is deprecated: use C
	fault fault_b = FAULT_B; // #warning: is deprecated: use C
}
