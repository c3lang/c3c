module init_called_directly;

int count;

fn void setup() @init { count++; }

fn void init_function_runs_again_when_called() @test
{
	assert(count == 1);
	setup();
	setup();
	assert(count == 3);
}
