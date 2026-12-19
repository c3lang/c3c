module std::collections::map;

const int DEFAULT_INITIAL_CAPACITY = 16;
const int MAXIMUM_CAPACITY = 1 << 30;
const float DEFAULT_LOAD_FACTOR = 0.75;
const Allocator MAP_HEAP_ALLOCATOR = (Allocator)&dummy_allocator;

int dummy_allocator @private;

fn uint rehash(uint hash) @inline @private
{
	hash ^= (hash >> 20) ^ (hash >> 12);
	return hash ^ ((hash >> 7) ^ (hash >> 4));
}

macro int index_for(uint hash, sz capacity) @private
{
	return (int)(hash & ((uint)capacity - 1u));
}
