module std::os::darwin::cf @feat(DARWIN) @link("CoreFoundation.framework");

typedef CFAllocatorRef = void*;
typedef CFAllocatorContextRef = void*;
alias CFOptionFlags = usz;

macro CFAllocatorRef default_allocator() => allocatorGetDefault();
macro void CFAllocatorRef.dealloc(CFAllocatorRef allocator, void* ptr) => allocatorDeallocate(allocator, ptr);
macro void* CFAllocatorRef.alloc(CFAllocatorRef allocator, sz size) => allocatorAllocate(allocator, size, 0);
macro sz CFAllocatorRef.get_preferred_size(CFAllocatorRef allocator, sz req_size) => allocatorGetPreferredSizeForSize(allocator, req_size, 0);
macro void CFAllocatorRef.set_default(CFAllocatorRef allocator) => allocatorSetDefault(allocator);

extern fn CFAllocatorRef allocatorCreate(CFAllocatorRef allocator, CFAllocatorContextRef context) @cname("CFAllocatorCreate");
extern fn void allocatorDeallocate(CFAllocatorRef allocator, void* ptr) @cname("CFAllocatorDeallocate");
extern fn CFAllocatorRef allocatorGetDefault() @cname("CFAllocatorGetDefault");
extern fn void allocatorSetDefault(CFAllocatorRef allocator) @cname("CFAllocatorSetDefault");
extern fn void* allocatorAllocate(CFAllocatorRef allocator, CFIndex size, CFOptionFlags hint) @cname("CFAllocatorAllocate");
extern fn CFIndex allocatorGetPreferredSizeForSize(CFAllocatorRef allocator, CFIndex size, CFOptionFlags hint) @cname("CFAllocatorGetPreferredSizeForSize");
