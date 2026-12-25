module fallback_pages;

// Records the last allocation and the number of live ones, and can be told to fail.
struct PageBackingAllocator (Allocator)
{
	void* last_start;
	sz last_size;
	int live;
	bool fail;
}

fn void*? PageBackingAllocator.acquire(&self, sz size, AllocInitType init_type, sz alignment) @dynamic
{
	if (self.fail) return mem::OUT_OF_MEMORY~;
	void* ptr = mem.acquire(size, init_type, alignment)!;
	self.last_start = ptr;
	self.last_size = size;
	self.live++;
	return ptr;
}

fn void*? PageBackingAllocator.resize(&self, void* ptr, sz new_size, sz alignment) @dynamic
{
	if (self.fail) return mem::OUT_OF_MEMORY~;
	return mem.resize(ptr, new_size, alignment);
}

fn void PageBackingAllocator.release(&self, void* ptr, bool aligned) @dynamic
{
	self.live--;
	mem.release(ptr, aligned);
}

// The returned memory must be inside of what was requested from the backing allocator.
fn void check_aligned_pages(Allocator a, PageBackingAllocator* backing)
{
	for (sz alignment = 32; alignment <= 4096; alignment *= 2)
	{
		for (sz size = 64; size <= 192; size += 8)
		{
			void* ptr = a.acquire(size, NO_ZERO, alignment)!!;
			assert(mem::ptr_is_aligned(ptr, alignment));
			sz available = (sz)(backing.last_start + backing.last_size - ptr);
			assert(available >= size, "Alignment %d: requested %d bytes, but only %d available", alignment, size, available);
		}
	}
}

// A failed resize must leave the old memory intact.
fn void check_failed_resize(Allocator a, PageBackingAllocator* backing)
{
	char* ptr = a.acquire(128, NO_ZERO, 0)!!;
	ptr[:128] = 0x5a;
	backing.fail = true;
	assert(@catch(a.resize(ptr, 256, 0)) == mem::OUT_OF_MEMORY);
	backing.fail = false;
	foreach (c : ptr[:128]) assert(c == 0x5a);
}

module fallback_pages_backed_test @test;
import fallback_pages, std::core::mem::allocators;

fn void aligned_page_is_large_enough()
{
	PageBackingAllocator backing;
	BackedArenaAllocator* a = allocators::new_backed_allocator(16, &backing)!!;
	fallback_pages::check_aligned_pages(a, &backing);
	a.destroy();
	assert(backing.live == 0);
}

fn void failed_resize_keeps_page()
{
	PageBackingAllocator backing;
	BackedArenaAllocator* a = allocators::new_backed_allocator(16, &backing)!!;
	fallback_pages::check_failed_resize(a, &backing);
	a.destroy();
	assert(backing.live == 0, "%d allocation(s) leaked", backing.live);
}

fn void resized_page_survives_reset_to_mark()
{
	PageBackingAllocator backing;
	BackedArenaAllocator* a = allocators::new_backed_allocator(16, &backing)!!;
	char* ptr = a.acquire(64, NO_ZERO, 0)!!;
	ptr[:64] = 0x5a;
	sz mark = a.mark();
	a.acquire(64, NO_ZERO, 0)!!;
	ptr = a.resize(ptr, 128, 0)!!;
	a.reset(mark);
	// The arena itself and the page from before the mark.
	assert(backing.live == 2, "Expected 2 live allocations, was %d", backing.live);
	foreach (c : ptr[:64]) assert(c == 0x5a);
	a.destroy();
	assert(backing.live == 0);
}

module fallback_pages_temp_test @test @feat(!POSIX & !WIN32, !VMEM_TEMP);
import fallback_pages, std::core::mem::allocators;

fn void aligned_page_is_large_enough()
{
	PageBackingAllocator backing;
	TempAllocator* a = allocators::new_temp_allocator(&backing, 64)!!;
	fallback_pages::check_aligned_pages(a, &backing);
	a.free();
	assert(backing.live == 0);
}

fn void failed_resize_keeps_page()
{
	PageBackingAllocator backing;
	TempAllocator* a = allocators::new_temp_allocator(&backing, 64)!!;
	fallback_pages::check_failed_resize(a, &backing);
	a.free();
	assert(backing.live == 0, "%d allocation(s) leaked", backing.live);
}
