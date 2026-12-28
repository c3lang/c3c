// #opt: --use-stdlib=no
module test;
struct Elem { int c; int[2] q; }
struct Tab { int a; Elem[3] b; }
union Pun { int a; float f; }
struct Anon { struct { int lo; } union { int ui; char[4] uc; } }
union Zero { char i; struct { char a; } }
const Tab T = { 1, { { 5, { 1, 2 } }, { 7, { 3, 4 } }, { 9, { 5, 6 } } } };
const U = (Tab){ 1, { { 5, { 1, 2 } }, { 7, { 3, 4 } }, { 9, { 5, 6 } } } };
const Pun P = { .a = 1 };
const Anon A = { .ui = 3 };
const Zero Z = {};

$assert T.a == 1;
$assert T.b[1].c == 7;
$assert T.b[2].q[1] == 6;
$assert U.b[1].c == 7;
$assert U.b[0].q[0] == 1;
$assert P.a == 1;
$assert A.ui == 3;
$assert A.lo == 0;
$assert Z.a == 0;
$assert P.f == 0; // #error: requires a compile time constant
