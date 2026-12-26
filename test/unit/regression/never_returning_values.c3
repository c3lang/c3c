module never_returning_values;
// Values of expressions that never return.

faultdef OOPS;
struct Data { int[4] v; char c; }
Data data;

fn int first(int a, String s, int128 w, Data d) => a;

fn int argument(bool run) => run ? first(OOPS~!!, "a", 3, {}) : 1;
fn int struct_argument(bool run) => run ? first(1, OOPS~!!, 3, OOPS~!!) : 2;
fn bool and(bool run) => run && OOPS~!!;
fn bool or(bool skip) => skip || OOPS~!!;

fn bool equal(bool run, int a) => run && a == OOPS~!!;
fn bool less(bool run, double a) => run && OOPS~!! < a;
fn bool equal_string(bool run, String s) => run && s != OOPS~!!;
fn bool equal_vector(bool run, int[<2>] v) => run && OOPS~!! == v;
fn bool equal_wide(bool run, int128 w) => run && w == OOPS~!!;
fn int arithmetic(bool run, int a) => run ? a + OOPS~!! : 4;

fn int assignment(bool run)
{
	if (!run) return 3;
	data = OOPS~!!;
	return 0;
}

fn void compile() @test
{
	assert(argument(false) == 1 && struct_argument(false) == 2);
	assert(!equal(false, 1) && !less(false, 1) && !equal_string(false, "a") && !equal_vector(false, {}) && !equal_wide(false, 1));
	assert(arithmetic(false, 1) == 4);
	assert(!and(false) && or(true) && assignment(false) == 3);
}
