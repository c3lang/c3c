// #opt: --use-stdlib=no
module test;

<* @param [&in] a *>
fn void on_pointer(int* a) {}

<* @param [&in] a *>
fn void on_slice(int[] a) {}

<* @param [&in] a *>
fn void on_string(String a) {}

<* @param [&in] a *>
fn void on_any(any a) {}

<* @param [&in] a *> // #error: '&' can only be added to pointer type parameters
fn void on_int(int a) {}

<* @param [in] a *> // #error: may only be added to pointers and slices
fn void in_on_int(int a) {}
