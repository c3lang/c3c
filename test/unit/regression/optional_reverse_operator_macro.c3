module optional_reverse_operator_macro;

faultdef BAD;

struct Ops { int a; }

macro int Ops.@sub(Ops self, int #x) @operator_r(-) => self.a + (#x ?? 7) * 2;

fn int? opt(int n) => n < 0 ? BAD~ : n;
fn Ops ops() => { 1 };

fn int? sub(int n) => opt(n) - ops();

fn void fault_handled_in_reverse_operator() @test
{
	assert(sub(3)!! == 7);
	int val = sub(-1) ?? -100;
	assert(val == 15, "Was %s", val);
}
