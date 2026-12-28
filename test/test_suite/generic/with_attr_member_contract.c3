// #opt: --use-stdlib=no
module test;
<* @require Type::size > 1 *>
struct Foo <Type> { Type a; }

// Ordinary contracts are fine
<* @require x > 0 *>
fn void func(int x) <.Foo> {}
<* @require x > 0 *>
macro mac(x) <.Foo> {}
<* @require x > 0 *>
alias Callback <.Foo> = fn void(int x);

<* @require Type::size > 1 *> // #error: '@require' is only allowed on the definition of the generic, not on its extensions or members
struct Bar <.Foo> { Type b; }
int a;
<* @require Type::size > 1 *> // #error: '@require' is only allowed on the definition of the generic, not on its extensions or members
const int BAZ <.Foo> = 1;
int b;
<* @require Type::size > 1 *> // #error: '@require' is only allowed on the definition of the generic, not on its extensions or members
int glob <.Foo>;
int c;
<* @require Type::size > 1 *> // #error: '@require' is only allowed on the definition of the generic, not on its extensions or members
int glob1, glob2 <.Foo>;
int d;
<* @require Type::size > 1 *> // #error: '@require' is only allowed on the definition of the generic, not on its extensions or members
alias Alias <.Foo> = Type;
int e;
<* @require Type::size > 1 *> // #error: '@require' is only allowed on the definition of the generic, not on its extensions or members
alias glob_alias <.Foo> = a;

module test2 <Type>;
struct Foo2 { Type a; }

module test2 <.Foo2>;
<* @require Type::size > 1 *> // #error: '@require' is only allowed on the definition of the generic, not on its extensions or members
struct Bar2 { Type b; }

<* @require Type::size > 1 *>
module test3 <Type>;
struct Foo3 { Type a; }
<* @require x > 0 *>
fn void func3(int x) {}
<* @require x > 0 *>
macro mac3(x) {}
<* @require x > 0 *>
alias Callback3 = fn void(int x);
<* @require Type::size > 1 *> // #error: '@require' is only allowed on the definition of the generic, not on its extensions or members
struct Bar3 { Type b; }
int f;
<* @require Type::size > 1 *> // #error: '@require' is only allowed on the definition of the generic, not on its extensions or members
const int BAZ3 = 1;
int g;
<* @require Type::size > 1 *> // #error: '@require' is only allowed on the definition of the generic, not on its extensions or members
int glob3;
int h;
<* @require Type::size > 1 *> // #error: '@require' is only allowed on the definition of the generic, not on its extensions or members
alias Alias3 = Type;
int i;
<* @require Type::size > 1 *> // #error: Contracts are only used for modules, functions and macros
alias module_alias = module test;
