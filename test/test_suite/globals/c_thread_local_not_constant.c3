// #backend: c
module test;

int g;
tlocal uptr a = (uptr)&g + 4; // #error: can't initialize a thread local
fn uptr f()
{
	return a;
}
fn void main()
{
	f();
}
