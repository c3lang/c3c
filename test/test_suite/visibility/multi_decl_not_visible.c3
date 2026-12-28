// #opt: --use-stdlib=no
module foo;
int a, b, c @private;
int d, e @local;
int g, h <Type> @private;
int o, p <.g> @private;

module foo @local;
int i, j;
int k, l @public;

module foo;
fn int same_module() => a + b + c + k + l;
fn int other_section1() => d; // #error: 'd' could not be found
fn int other_section2() => e; // #error: 'e' could not be found
fn int other_section3() => i; // #error: 'i' could not be found
fn int other_section4() => j; // #error: 'j' could not be found

module bar @private;
int a, b;
int m, n @public;

module test;
import foo, bar;
fn int test1() => foo::a; // #error: is '@private' and not visible
fn int test2() => foo::b; // #error: is '@private' and not visible
fn int test3() => foo::c; // #error: is '@private' and not visible
fn int test4() => bar::a; // #error: is '@private' and not visible
fn int test5() => bar::b; // #error: is '@private' and not visible
fn int test6() => foo::g{int}; // #error: is '@private' and not visible
fn int test7() => foo::h{int}; // #error: is '@private' and not visible
fn int test8() => foo::o{int}; // #error: is '@private' and not visible
fn int test9() => foo::p{int}; // #error: is '@private' and not visible
fn int test10() => bar::m + bar::n;
