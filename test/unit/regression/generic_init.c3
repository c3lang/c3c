module generic_init_test;

int init_sum;

struct Foo <Type> { Type a; }

fn void setup() <.Foo> @init { init_sum += (int)Type::size; }
fn void instance_test() <.Foo> @test {}

fn void init_runs_for_each_instance() @test
{
	Foo{int} a;
	Foo{char} b;
	assert(init_sum == 5);
}

fn void tests_exist_for_each_instance() @test
{
	int found;
	foreach (name : $$TEST_NAMES)
	{
		if (name.starts_with("generic_init_test::instance_test{")) found++;
	}
	assert(found == 2);
}
