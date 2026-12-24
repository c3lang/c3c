module std::collections::list_common;

<*
 IMPORTANT The returned array must be freed using free_aligned.
*>
macro list_to_aligned_array($Type, self, Allocator allocator)
{
	if (!self.size) return ($Type[]){};
	$Type[] result = alloc::alloc_array_aligned(allocator, $Type, self.size);
	result[..] = self.entries[:self.size];
	return result;
}

macro list_to_array($Type, self, Allocator allocator)
{
	if (!self.size) return ($Type[]){};
	$Type[] result = alloc::alloc_array(allocator, $Type, self.size);
	result[..] = self.entries[:self.size];
	return result;
}

macro void list_reverse(self)
{
	if (self.size < 2) return;
	sz half = self.size / 2;
	sz end = self.size - 1;
	for (sz i = 0; i < half; i++)
	{
		@swap(self.entries[i], self.entries[end - i]);
	}
}

<*
 Single pass, stable compaction: removes all null entries.
*>
macro sz list_compact(self)
{
	sz size = self.size;
	sz write = 0;
	for (sz read = 0; read < size; read++)
	{
		if (!self.entries[read]) continue;
		if (write != read) self.entries[write] = self.entries[read];
		write++;
	}
	self.size = write;
	return size - write;
}

<*
 Single pass, stable removal of all entries equal to value.
*>
macro sz list_remove_item(self, value)
{
	sz size = self.size;
	sz write = 0;
	for (sz read = 0; read < size; read++)
	{
		if (equals(self.entries[read], value)) continue;
		if (write != read) self.entries[write] = self.entries[read];
		write++;
	}
	self.size = write;
	return size - write;
}


macro sz list_remove_if(self, filter, bool $invert, ctx = ...)
{
	sz size = self.size;
	sz write = 0;
	for (sz read = 0; read < size; read++)
	{
		$if $invert:
			bool keep = filter(&self.entries[read], ...ctx);
		$else
			bool keep = !filter(&self.entries[read], ...ctx);
		$endif
		if (keep)
		{
			if (write != read) self.entries[write] = self.entries[read];
			write++;
		}
	}
	self.size = write;
	return size - write;
}
