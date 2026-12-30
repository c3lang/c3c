module global_address_offset;

int[8] arr;
struct Foo
{
	int x;
	int[4] y;
}
Foo[3] foos;

fn void callback() {}

int* deref_offset = &*(&arr[0] + 1);
int* deref_cast = &*(int*)((uptr)&arr + 4);
int* deref_subscript = &(*(int[4]*)(&arr[0] + 1))[2];
void* void_offset = (void*)(&arr[0] + 1);
iptr iptr_offset = (iptr)&arr + 4;
iptr iptr_member = (iptr)&foos[1].y[2] + 3;
uptr uptr_offset = (uptr)(&foos[0] + 1);
uptr callback_offset = (uptr)&callback + 4;

fn void address_offsets() @test @feat(!EMSCRIPTEN)
{
	int* a = &arr[0];
	Foo* f = &foos[0];
	assert(deref_offset == a + 1);
	assert(deref_cast == a + 1);
	assert(deref_subscript == a + 3);
	assert(void_offset == a + 1);
	assert(iptr_offset == (iptr)(a + 1));
	assert(iptr_member == (iptr)&f[1].y[2] + 3);
	assert(uptr_offset == (uptr)(f + 1));
	void* callback_ptr = &callback;
	assert(callback_offset == (uptr)callback_ptr + 4);
}
