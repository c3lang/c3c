module weaklink_symbols::defs;

int found @export("weaklink_found") = 5;
int? found_optional @export("weaklink_found_optional") = 7;
fn int increment(int value) @export("weaklink_increment") => value + 1;

module weaklink_symbols;

alias Callback = fn int(int);

extern int found @weaklink @cname("weaklink_found");
extern int? found_optional @weaklink @cname("weaklink_found_optional");
extern fn int increment(int value) @weaklink @cname("weaklink_increment");

fn void present() @test
{
	Callback callback = &increment;
	assert(&found != null && callback != null);
	assert(found == 5);
	assert(found_optional!! == 7);
	assert(increment(1) == 2 && callback(2) == 3);
}

// Windows and MacOS don't link with a missing symbol by default.
module weaklink_symbols::missing @feat(LINUX);

struct Pair { int first; int second; }
struct Holder { Callback callback; int* pointer; }
alias Callback = fn int(int);

extern int variable @weaklink @cname("weaklink_missing_variable");
extern Pair pair @weaklink @cname("weaklink_missing_pair");
extern int[4] array @weaklink @cname("weaklink_missing_array");
extern int? optional @weaklink @cname("weaklink_missing_optional");
extern fn int function(int value) @weaklink @cname("weaklink_missing_function");
alias function_alias = function;

fn bool is_null(void* pointer) @noinline => pointer == null;

fn void variables() @test
{
	assert(is_null(&variable));
	assert(is_null(&pair));
	assert(is_null(&array));
	if (&variable) variable = 1;
}

fn void functions() @test
{
	Callback callback = &function_alias;
	Holder holder = { &function, &variable };
	assert(is_null((void*)&function));
	assert(callback == null && holder.callback == null && holder.pointer == null);
	assert(!&function);
	if (&function) function(1);
}

fn void optionals() @test
{
	// Only has to link.
	if (!is_null(null)) optional = 1;
}
