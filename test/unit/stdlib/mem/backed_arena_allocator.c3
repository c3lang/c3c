module backed_arena_allocator_test @test;
import std::core::mem::allocators;

fn void reset_after_pages_no_oob()
{
	BackedArenaAllocator* a = allocators::new_backed_allocator(16, mem)!!;
	for (int i = 0; i < 300; i++)
	{
		a.acquire(64, NO_ZERO, 0)!!;
	}
	a.reset(0);
	a.destroy();
}

fn void destroy_after_pages_no_oob()
{
	BackedArenaAllocator* a = allocators::new_backed_allocator(16, mem)!!;
	for (int i = 0; i < 300; i++)
	{
		a.acquire(64, NO_ZERO, 0)!!;
	}
	a.destroy();
}

fn void reset_mixed_inline_and_pages()
{
	BackedArenaAllocator* a = allocators::new_backed_allocator(128, mem)!!;
	a.acquire(8, NO_ZERO, 0)!!;
	for (int i = 0; i < 50; i++)
	{
		a.acquire(64, NO_ZERO, 0)!!;
		a.acquire(4, NO_ZERO, 0)!!;
	}
	a.reset(0);
	a.acquire(8, NO_ZERO, 0)!!;
	a.destroy();
}

fn void reset_after_page_resizes_no_oob()
{
	char[] buf = mem::alloc_array(char, 8192);
	defer mem::free(buf);
	ArenaAllocator backing;
	backing.init(buf);
	BackedArenaAllocator* a = allocators::new_backed_allocator(16, &backing)!!;
	// Placed right after the 16 byte arena.
	char* guard = backing.acquire(64, NO_ZERO, 0)!!;
	guard[:64] = 0x5a;
	void* ptr = a.acquire(32, NO_ZERO, 0)!!;
	for (int i = 0; i < 40; i++)
	{
		ptr = a.resize(ptr, 32, 0)!!;
	}
	a.reset(0);
	foreach (i, c : guard[:64]) assert(c == 0x5a, "reset overwrote byte %d after the arena", i);
	a.destroy();
}

fn void reset_full_arena_no_oob()
{
	char[] buf = mem::alloc_array(char, 1024);
	defer mem::free(buf);
	ArenaAllocator backing;
	backing.init(buf);
	BackedArenaAllocator* a = allocators::new_backed_allocator(16, &backing)!!;
	backing.acquire(64, NO_ZERO, 0)!!;
	char* after = (char*)&a.data + 16;
	// Fill the arena exactly, so that the page is marked as past the end of it.
	a.acquire(1, NO_ZERO, 0)!!;
	sz overhead = a.used - 1;
	a.reset(0);
	a.acquire(a.capacity - overhead, NO_ZERO, 0)!!;
	assert(a.used == a.capacity);
	a.acquire(32, NO_ZERO, 0)!!;
	*after = 0x5a;
	a.reset(0);
	assert(*after == 0x5a, "reset wrote after the arena");
	a.destroy();
}
