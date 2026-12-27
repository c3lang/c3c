module optional_global_threads;
import std::thread;

faultdef SHARED_FAULT;

int? g_shared = 1;
tlocal int? g_local = 1;

fn void optional_global_fault_is_shared() @test
{
	Thread t;
	t.create(fn int(void* arg) {
		g_shared = SHARED_FAULT~;
		g_local = SHARED_FAULT~;
		return 0;
	}, null)!!;
	t.join()!!;
	assert(@catch(g_shared) == SHARED_FAULT);
	assert(g_local!! == 1);
}
