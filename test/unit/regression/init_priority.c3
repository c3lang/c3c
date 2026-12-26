module init_priority;

int[3] order;
int count;

fn void late() @init(3000) { order[count++] = 3000; }
fn void early() @init(2000) { order[count++] = 2000; }
fn void last() @init { order[count++] = 65535; }

fn void init_runs_by_priority() @test
{
	assert(count == 3);
	assert(order[0] == 2000 && order[1] == 3000 && order[2] == 65535);
}

int[4] adjacent;
int adjacent_count;

fn void second() @init(2) { adjacent[adjacent_count++] = 2; }
fn void first() @init(1) { adjacent[adjacent_count++] = 1; }
fn void after() @init(701) { adjacent[adjacent_count++] = 701; }
fn void before() @init(700) { adjacent[adjacent_count++] = 700; }

fn void adjacent_priorities_are_distinct() @test
{
	assert(adjacent == { 1, 2, 700, 701 });
}
