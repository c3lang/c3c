// Copyright (c) 2021-2024 Christoffer Lerno. All rights reserved.
// Use of self source code is governed by the MIT license
// a copy of which can be found in the LICENSE_STDLIB file.
module std::collections::list <Type>;
import std::io, std::math, std::collections::list_common;

alias ElementPredicate = fn bool(Type *type);
alias ElementTest = fn bool(Type *type, any context);
const ELEMENT_IS_EQUATABLE = types::is_equatable_type(Type);
const ELEMENT_IS_POINTER = Type::kind == POINTER;
const ELEMENT_SIZE = Type::size;

const Allocator LIST_HEAP_ALLOCATOR = (Allocator)&dummy;

const List ONHEAP = { .allocator = LIST_HEAP_ALLOCATOR };

macro bool type_is_overaligned() => Type::alignment > mem::DEFAULT_MEM_ALIGNMENT;

struct List (Printable)
{
	sz size;
	sz capacity;
	Allocator allocator;
	Type *entries;
}

<*
 Initialize the list with the given allocator.

 @param [&init] self : "The list"
 @param [&inout] allocator : "The allocator to use"
 @param initial_capacity : "The initial capacity to reserve"
 @return "The list itself"

 @require initial_capacity >= 0 : "The initial capacity may not be negative"
 @require initial_capacity < sz::max / ELEMENT_SIZE / 2 : "The initial capacity is too large"
*>
fn List* List.init(&self, Allocator allocator, sz initial_capacity = 16)
{
	self.allocator = allocator;
	self.size = 0;
	self.capacity = 0;
	self.entries = null;
	self.reserve(initial_capacity);
	return self;
}


<*
 Initialize the list using the temp allocator.

 @param [&init] self : "The list"
 @param initial_capacity : "The initial capacity to reserve"
 @return "The list itself"

 @require initial_capacity >= 0 : "The initial capacity may not be negative"
 @require initial_capacity < sz::max / ELEMENT_SIZE / 2 : "The initial capacity is too large"
*>
fn List* List.tinit(&self, sz initial_capacity = 16)
{
	return self.init(tmem, initial_capacity) @inline;
}

<*
 Initialize a new list with an array.

 @param [&init] self : "The list"
 @param [&inout] allocator : "The allocator to use"
 @param [in] values : "The values to initialize the list with"
 @return "The list itself"

 @require self.size == 0 : "The List must be empty"
*>
fn List* List.init_with_array(&self, Allocator allocator, Type[] values)
{
	self.init(allocator, values.len) @inline;
	self.push_all(values) @inline;
	return self;
}

<*
 Initialize a temporary list with an array.

 @param [&init] self : "The list"
 @param [in] values : "The values to initialize the list with"
 @return "The list itself"

 @require self.size == 0 : "The List must be empty"
*>
fn List* List.tinit_with_array(&self, Type[] values)
{
	self.tinit(values.len) @inline;
	self.push_all(values) @inline;
	return self;
}

<*
 Initialize the list with the elements of an existing array, using the array as its storage
 rather than copying it. The array must have been allocated by the allocator if the list is
 to grow or be freed.

 @param [&init] self : "The list"
 @param [&inout] allocator : "The allocator to use"
 @param [inout] types : "The array to wrap"

 @require !self.is_initialized() : "The List must not be allocated"
*>
fn void List.init_wrapping_array(&self, Allocator allocator, Type[] types)
{
	self.allocator = allocator;
	self.capacity = types.len;
	self.entries = types.ptr;
	@list_set_size(self, types.len);
}

<*
 @param [&in] self : "The list"
 @return "True if the list has been initialized, false if it is zeroed or ONHEAP and still unused"
*>
fn bool List.is_initialized(&self) @inline => self.allocator != null && self.allocator != (Allocator)&dummy;


fn sz? List.to_format(&self, Formatter* formatter) @dynamic
{
	return formatter.printf("%s", self.entries[:self.size]);
}

<*
 Add an element last in the list.

 @param [&inout] self : "The list"
 @param element : "The element to add"
*>
fn void List.push(&self, Type element) @inline
{
	if (self.size >= self.capacity) self.reserve(1);
	self.entries[@list_set_size(self, self.size + 1)] = element;
}

<*
 Remove the last element and return it.

 @param [&inout] self : "The list"
 @return "The removed element"
 @return? NO_MORE_ELEMENT : "If the list is empty"
*>
fn Type? List.pop(&self)
{
	if (!self.size) return NO_MORE_ELEMENT~;
	defer @list_set_size(self, self.size - 1);
	return self.entries[self.size - 1];
}

<*
 Remove all elements, keeping the capacity.

 @param [&inout] self : "The list"
*>
fn void List.clear(&self)
{
	@list_set_size(self, 0);
}

<*
 Remove the first element and return it.

 @param [&inout] self : "The list"
 @return "The removed element"
 @return? NO_MORE_ELEMENT : "If the list is empty"
*>
fn Type? List.pop_first(&self)
{
	if (!self.size) return NO_MORE_ELEMENT~;
	defer self.remove_at(0);
	return self.entries[0];
}

<*
 Remove the element at "index", preserving the order of the rest.

 @param [&inout] self : "The list"
 @param index : "The index of the element to remove"

 @require index < self.size && index >= 0 : "Index out of bounds"
*>
fn void List.remove_at(&self, sz index) @inline
{
	list_remove_at{Type::alignment}((ListPrivate*)self, index, ELEMENT_SIZE);
}

<*
 Removes an element at "index" by copying the last element to this slot and reducing
 the length by 1.

 @param [&inout] self : "The list"
 @param index : "The index of the element to remove"

 @require index < self.size && index >= 0 : "Index out of bounds"
*>
fn void List.remove_unordered_at(&self, sz index)
{
	sz new_size = self.size - 1;
	defer @list_set_size(self, new_size);
	if (!new_size || index == new_size) return;
	self.entries[index] = self.entries[new_size];
}

<*
 Add all elements of another list last in this list.

 @param [&inout] self : "The list"
 @param [&in] other_list : "The list to add the elements from, which may not share elements with this list"
*>
fn void List.add_all(&self, List* other_list)
{
	if (!other_list.size) return;
	self.reserve(other_list.size);
	sz index = @list_set_size(self, self.size + other_list.size);
	foreach (&value : other_list)
	{
		self.entries[index++] = *value;
	}
}


<*
 Copy the elements to a new array.

 IMPORTANT The returned array must be freed using free_aligned.

 @param [&in] self : "The list"
 @param [&inout] allocator : "The allocator to use for the array"
 @return "The new array"
*>
fn Type[] List.to_aligned_array(&self, Allocator allocator)
{
	return list_common::list_to_aligned_array(Type, self, allocator);
}

<*
 Copy the elements to a new array.

 @param [&in] self : "The list"
 @param [&inout] allocator : "The allocator to use for the array"
 @return "The new array"

 @require !type_is_overaligned() : "This function is not available on overaligned types"
*>
macro Type[] List.to_array(&self, Allocator allocator)
{
	return list_common::list_to_array(Type, self, allocator);
}

<*
 Copy the elements to a new array allocated with the temp allocator.

 @param [&in] self : "The list"
 @return "The new array"
*>
fn Type[] List.to_tarray(&self)
{
	return type_is_overaligned() ??? self.to_aligned_array(tmem) : self.to_array(tmem);
}

<*
 Reverse the elements in a list.

 @param [&inout] self : "The list"
*>
fn void List.reverse(&self)
{
	list_common::list_reverse(self);
}

<*
 Get the elements as a slice, which is only valid until the list is modified.

 @param [&in] self : "The list"
 @return "A slice of the elements in the list"

 @pure
*>
fn Type[] List.array_view(&self)
{
	return self.entries[:self.size];
}


<*
 Add the values of an array to this list.

 @param [&inout] self : "The list"
 @param [in] array : "The values to add, which may not overlap the elements of this list"

 @ensure self.size >= array.len
*>
fn void List.push_all(&self, Type[] array)
{
	if (!array.len) return;
	self.reserve(array.len);
	sz index = @list_set_size(self, self.size + array.len);
	self.entries[index : array.len] = array[..];
}

<*
 Insert an element first in the list.

 @param [&inout] self : "The list"
 @param type : "The element to insert"
*>
fn void List.push_front(&self, Type type) @inline
{
	self.insert_at(0, type);
}

<*
 Insert an element at "index", moving the elements from that index one step towards the end.

 @param [&inout] self : "The list"
 @param index : "The index the element will have"
 @param type : "The element to insert"

 @require index <= self.size && index >= 0 : "Insert was out of bounds"
*>
fn void List.insert_at(&self, sz index, Type type)
{
	self.reserve(1);
	sz old_size = @list_set_size(self, self.size + 1);
	mem::move(&self.entries[index + 1], &self.entries[index], (old_size - index) * Type::size);
	self.entries[index] = type;
}

<*
 @param [&inout] self : "The list"
 @param index : "The index of the element to set"
 @param type : "The new value"

 @require index < self.size && index >= 0 : "Index out of bounds"
*>
fn void List.set_at(&self, sz index, Type type)
{
	self.entries[index] = type;
}

<*
 Remove the last element.

 @param [&inout] self : "The list"
 @return? NO_MORE_ELEMENT : "If the list is empty"
*>
fn void? List.remove_last(&self) @maydiscard
{
	if (!self.size) return NO_MORE_ELEMENT~;
	@list_set_size(self, self.size - 1);
}

<*
 Remove the first element, preserving the order of the rest.

 @param [&inout] self : "The list"
 @return? NO_MORE_ELEMENT : "If the list is empty"
*>
fn void? List.remove_first(&self) @maydiscard
{
	if (!self.size) return NO_MORE_ELEMENT~;
	self.remove_at(0);
}

<*
 @param [&in] self : "The list"
 @return "The first element"
 @return? NO_MORE_ELEMENT : "If the list is empty"
 @pure
*>
fn Type? List.first(&self)
{
	if (!self.size) return NO_MORE_ELEMENT~;
	return self.entries[0];
}

<*
 @param [&in] self : "The list"
 @return "The last element"
 @return? NO_MORE_ELEMENT : "If the list is empty"
 @pure
*>
fn Type? List.last(&self)
{
	if (!self.size) return NO_MORE_ELEMENT~;
	return self.entries[self.size - 1];
}

<*
 @param [&in] self : "The list"
 @return "True if the list is empty"
 @pure
*>
fn bool List.is_empty(&self) @inline
{
	return !self.size;
}

<*
 @param [&in] self : "The list"
 @return "The size in bytes of the elements in the list"
 @pure
*>
fn sz List.byte_size(&self) @inline
{
	return ELEMENT_SIZE * self.size;
}

<*
 @param [&in] self : "The list"
 @return "The number of elements in the list"
 @pure
*>
fn sz List.len(&self) @operator(len) @inline
{
	return self.size;
}

<*
 @param [&in] self : "The list"
 @param index : "The index of the element to retrieve"
 @return "The element at the index"

 @require index < self.size && index >= 0 : "Access out of bounds"
 @pure
*>
fn Type List.get(&self, sz index) @inline
{
	return self.entries[index];
}

<*
 Free the memory held by the list. It remains initialized, and may be used again with the same allocator.

 @param [&inout] self : "The list"
*>
fn void List.free(&self)
{
	list_free((ListPrivate*)self, ELEMENT_SIZE, Type::alignment);
}

<*
 Swap two elements.

 @param [&inout] self : "The list"
 @param i : "The index of one of the elements"
 @param j : "The index of the other element"

 @require i < self.size && i >= 0 : "The first index is out of bounds"
 @require j < self.size && j >= 0 : "The second index is out of bounds"
*>
fn void List.swap(&self, sz i, sz j)
{
	@swap(self.entries[i], self.entries[j]);
}

<*
 @param [&inout] self : "The list"
 @param filter : "The function to determine if it should be removed or not, it may not access the list"
 @return "The number of deleted elements"

 @require filter != null : "The function may not be null"
*>
fn sz List.remove_if(&self, ElementPredicate filter)
{
	sz old_size = self.size;
	defer @list_update_size_change(self, old_size, self.size);
	return list_common::list_remove_if(self, filter, false);
}

<*
 @param [&inout] self : "The list"
 @param selection : "The function to determine if it should be kept or not, it may not access the list"
 @return "The number of deleted elements"

 @require selection != null : "The function may not be null"
*>
fn sz List.retain_if(&self, ElementPredicate selection)
{
	sz old_size = self.size;
	defer @list_update_size_change(self, old_size, self.size);
	return list_common::list_remove_if(self, selection, true);
}

<*
 @param [&inout] self : "The list"
 @param filter : "The function to determine if it should be removed or not, it may not access the list"
 @param context : "The context to pass to the function"
 @return "The number of deleted elements"

 @require filter != null : "The function may not be null"
*>
fn sz List.remove_using_test(&self, ElementTest filter, any context)
{
	sz old_size = self.size;
	defer @list_update_size_change(self, old_size, self.size);
	return list_common::list_remove_if(self, filter, false, context);
}

<*
 @param [&inout] self : "The list"
 @param filter : "The function to determine if it should be kept or not, it may not access the list"
 @param context : "The context to pass to the function"
 @return "The number of deleted elements"

 @require filter != null : "The function may not be null"
*>
fn sz List.retain_using_test(&self, ElementTest filter, any context)
{
	sz old_size = self.size;
	defer @list_update_size_change(self, old_size, self.size);
	return list_common::list_remove_if(self, filter, true, context);
}

<*
 @param [&in] self : "The list"
 @param index : "The index of the element to retrieve"
 @return "The element at the index"

 @require index < self.size && index >= 0 : "Access out of bounds"
 @pure
*>
macro Type List.@item_at(&self, sz index) @operator([])
{
	return self.entries[index];
}

<*
 @param [&in] self : "The list"
 @param index : "The index of the element"
 @return "A pointer to the element, only valid until the list is modified"

 @require index < self.size && index >= 0 : "Access out of bounds"
 @pure
*>
fn Type* List.get_ref(&self, sz index) @operator(&[]) @inline
{
	return &self.entries[index];
}

<*
 @param [&inout] self : "The list"
 @param index : "The index of the element to set"
 @param value : "The new value"

 @require index < self.size && index >= 0 : "Access out of bounds"
*>
fn void List.set(&self, sz index, Type value) @operator([]=)
{
	self.entries[index] = value;
}

<*
 Make sure that there is capacity for more elements without a reallocation.

 @param [&inout] self : "The list"
 @param added : "The number of elements to make room for"

 @require added >= 0 : "The number of elements may not be negative"
 @require added < sz::max / ELEMENT_SIZE / 2 - self.size : "The resulting size is too large"
*>
fn void List.reserve(&self, sz added)
{
	list_reserve((ListPrivate*)self, added, ELEMENT_SIZE, Type::alignment);
}

<*
 Resizes the list, adding empty entries if the new length exceeds the current.

 @param [&inout] self : "The list"
 @param new_len : "The new length"

 @require new_len >= 0 : "The length may not be negative"
 @require new_len < sz::max / ELEMENT_SIZE / 2 : "The resulting size is too large"
*>
fn void List.resize(&self, sz new_len)
{
	sz len = self.len();
	switch
	{
		case new_len == len:
			break;
		case new_len < len:
			@list_set_size(self, new_len);
		default:
			ListPrivate* l = (ListPrivate*)self;
			sz added = new_len - len;
			if (new_len > l.capacity)
			{
				list_reserve(l, added, ELEMENT_SIZE, Type::alignment);
			}
			@list_set_size(self, new_len);
			mem::clear(l.entries + len * ELEMENT_SIZE, added * ELEMENT_SIZE, Type::alignment);
	}
}

// Functions for equatable types
<*
 @param [&in] self : "The list"
 @param type : "The value to search for"
 @return "The index of the first element equal to the value"
 @return? NOT_FOUND : "If the value is not in the list"
*>
fn sz? List.index_of(&self, Type type) @if (ELEMENT_IS_EQUATABLE)
{
	foreach (i, v : self)
	{
		if (equals(v, type)) return i;
	}
	return NOT_FOUND~;
}

<*
 @param [&in] self : "The list"
 @param type : "The value to search for"
 @return "The index of the last element equal to the value"
 @return? NOT_FOUND : "If the value is not in the list"
*>
fn sz? List.rindex_of(&self, Type type) @if (ELEMENT_IS_EQUATABLE)
{
	foreach_r (i, v : self)
	{
		if (equals(v, type)) return i;
	}
	return NOT_FOUND~;
}

<*
 @param [&in] self : "The list"
 @param other_list : "The list to compare with"
 @return "True if the lists have the same length and equal elements"
*>
fn bool List.equals(&self, List other_list) @if(ELEMENT_IS_EQUATABLE)
{
	if (self.size != other_list.size) return false;
	foreach (i, v : self)
	{
		if (!equals(v, other_list.entries[i])) return false;
	}
	return true;
}

<*
 Check for presence of a value in a list.

 @param [&in] self : "the list to find elements in"
 @param value : "The value to search for"
 @return "True if the value is found, false otherwise"
*>
fn bool List.contains(&self, Type value) @if(ELEMENT_IS_EQUATABLE)
{
	foreach (v : self)
	{
		if (equals(v, value)) return true;
	}
	return false;
}

<*
 @param [&inout] self : "The list to remove elements from"
 @param value : "The value to remove"
 @param unordered : "Do not preserve ordering"
 @return "true if the value was found"
*>
fn bool List.remove_last_item(&self, Type value, bool unordered = false) @if(ELEMENT_IS_EQUATABLE)
{
	return @ok(unordered ? self.remove_unordered_at(self.rindex_of(value)) : self.remove_at(self.rindex_of(value)));
}

<*
 @param [&inout] self : "The list to remove elements from"
 @param value : "The value to remove"
 @param unordered : "Do not preserve ordering"
 @return "true if the value was found"
*>
fn bool List.remove_first_item(&self, Type value, bool unordered = false) @if(ELEMENT_IS_EQUATABLE)
{
	return @ok(unordered ? self.remove_unordered_at(self.index_of(value)) : self.remove_at(self.index_of(value)));
}
<*
 @param [&inout] self : "The list to remove elements from"
 @param value : "The value to remove"
 @return "the number of deleted elements."
*>
fn sz List.remove_item(&self, Type value) @if(ELEMENT_IS_EQUATABLE)
{
	sz old_size = self.size;
	defer @list_update_size_change(self, old_size, self.size);
	return list_common::list_remove_item(self, value);
}

<*
 Remove all elements equal to any element in another list.

 @param [&inout] self : "The list"
 @param [&in] other_list : "The list with the values to remove"

 @require other_list != self : "A list may not be removed from itself"
*>
fn void List.remove_all_from(&self, List* other_list) @if(ELEMENT_IS_EQUATABLE)
{
	if (!other_list.size) return;
	sz old_size = self.size;
	defer @list_update_size_change(self, old_size, self.size);
	foreach (v : other_list) self.remove_item(v);
}

<*
 @param [&in] self : "The list"
 @return "The number of non-null values in the list"
 @pure
*>
fn sz List.compact_count(&self) @if(ELEMENT_IS_POINTER)
{
	sz vals = 0;
	foreach (v : self) if (v) vals++;
	return vals;
}

<*
 Remove all null elements, preserving the order of the rest.

 @param [&inout] self : "The list"
 @return "The number of removed elements"
*>
fn sz List.compact(&self) @if(ELEMENT_IS_POINTER)
{
	sz old_size = self.size;
	defer @list_update_size_change(self, old_size, self.size);
	return list_common::list_compact(self);
}

macro void @list_update_size_change(List* self, sz old_size, sz new_size) @private
{
	$if $feat(ASAN):
		if (old_size == new_size) return;
		list_asan_update_size_change((ListPrivate*)self, old_size, new_size, ELEMENT_SIZE);
	$endif
}

macro sz @list_set_size(List* self, sz size) @private
{
	return list_set_size((ListPrivate*)self, size, ELEMENT_SIZE);
}

module std::collections::list @private;
import std::math;

int dummy;

struct ListPrivate
{
	sz size;
	sz capacity;
	Allocator allocator;
	void *entries;
}

fn void list_asan_update_size_change(ListPrivate* self, sz old_size, sz new_size, sz element_size) @feat(ASAN)
{
	if (self.allocator.ptr != &allocators::LIBC_ALLOCATOR) return;
	sanitizer::annotate_contiguous_container(self.entries, self.entries + self.capacity * element_size,
		self.entries + old_size * element_size, self.entries + new_size * element_size);
}

macro void list_pre_free(ListPrivate* self, sz element_size)
{
	$if $feat(ASAN):
		if (!self.capacity) return;
		if (self.size == self.capacity) return;
		list_asan_update_size_change(self, self.size, self.capacity, element_size);
	$endif
}

fn void list_ensure_capacity(ListPrivate* self, sz min_capacity, sz element_size, sz alignment)
{
	if (!min_capacity) return;
	if (self.capacity >= min_capacity) return;

	// Get a proper allocator
	switch (self.allocator.ptr)
	{
		case &dummy:
			self.allocator = mem;
		case null:
			self.allocator = tmem;
		default:
			break;
	}

	list_pre_free(self, element_size); // Remove sanitizer annotation

	min_capacity = math::next_power_of_2(min_capacity);
	if (alignment > mem::DEFAULT_MEM_ALIGNMENT)
	{
		self.entries = alloc::realloc_aligned(self.allocator, self.entries, element_size * min_capacity, alignment: alignment)!!;
	}
	else
	{
		self.entries = alloc::realloc(self.allocator, self.entries, element_size * min_capacity);
	}
	self.capacity = min_capacity;
	$if $feat(ASAN):
		list_asan_update_size_change(self, self.capacity, self.size, element_size);
	$endif
}

fn void list_reserve(ListPrivate* self, sz added, sz element_size, sz alignment)
{
	sz new_size = self.size + added;
	if (self.capacity >= new_size) return;
	assert(new_size < sz::max / 2);
	sz new_capacity = self.capacity ? 2 * self.capacity : 16;
	while (new_capacity < new_size) new_capacity *= 2;
	list_ensure_capacity(self, new_capacity, element_size, alignment);
}

<*
 @param [&inout] self
 @require new_size >= 0 : "The new size cannot be negative"
 @require new_size == 0 || self.capacity > 0
*>
fn sz list_set_size(ListPrivate* self, sz new_size, sz element_size)
{
	sz old_size = self.size;
	$if $feat(ASAN):
		if (old_size != new_size) list_asan_update_size_change(self, old_size, new_size, element_size);
	$endif
	self.size = new_size;
	return old_size;
}

fn void list_free(ListPrivate* self, sz element_size, sz alignment)
{
	if (!self.allocator || self.allocator.ptr == &dummy || !self.capacity) return;

	list_pre_free(self, element_size); // Remove sanitizer annotation

	if (alignment > mem::DEFAULT_MEM_ALIGNMENT)
	{
		alloc::free_aligned(self.allocator, self.entries);
	}
	else
	{
		alloc::free(self.allocator, self.entries);
	}
	self.capacity = 0;
	self.size = 0;
	self.entries = null;
}

fn void list_remove_at(ListPrivate* self, sz index, sz element_size) <ALIGNMENT>
{
	sz new_size = self.size - 1;
	defer list_set_size(self, new_size, element_size);
	if (!new_size || index == new_size) return;
	void* start = self.entries + index * element_size;
	sz tail_size = new_size - index;
	mem::move(start, start + element_size, tail_size * element_size, ALIGNMENT, ALIGNMENT);
}
