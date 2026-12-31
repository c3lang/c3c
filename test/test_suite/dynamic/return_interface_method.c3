// #opt: --use-stdlib=no
module test @export;

interface Speaker
{
	fn void speak();
	fn void other() @optional;
}

struct Foo (Speaker)
{
	int x;
}

fn void Foo.speak(&self) @dynamic {}

struct Bar
{
	Speaker speaker;
	int x;
}

alias SpeakFn = fn void(void*);
Foo global;

fn SpeakFn from_param(Speaker t)
{
	return (SpeakFn)&t.speak;
}

fn SpeakFn from_optional_method(Speaker t)
{
	return (SpeakFn)&t.other;
}

fn SpeakFn from_pointer(Speaker* t)
{
	return (SpeakFn)&t.speak;
}

fn SpeakFn from_global()
{
	Speaker t = &global;
	return (SpeakFn)&t.speak;
}

fn SpeakFn from_local()
{
	Foo f;
	Speaker t = &f;
	return (SpeakFn)&t.speak;
}

fn SpeakFn from_member(Bar b)
{
	return (SpeakFn)&b.speaker.speak;
}

fn int* member_of_local()
{
	Bar b;
	return &b.x; // #error: A pointer or slice to a local variable will be invalid once
}

fn Speaker* interface_member_of_local()
{
	Bar b;
	return &b.speaker; // #error: A pointer or slice to a local variable will be invalid once
}
