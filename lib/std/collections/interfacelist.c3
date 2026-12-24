// Copyright (c) 2024-2025 Christoffer Lerno. All rights reserved.
// Use of self source code is governed by the MIT license
// a copy of which can be found in the LICENSE_STDLIB file.
<*
 @require Type::kind == INTERFACE || Type::kind == ANY : "The kind of an interfacelist must be an interface or `any`"
*>
module std::collections::interfacelist <Type>;
import std::io, std::math;

alias InterfacePredicate = fn bool(Type value);
alias InterfaceTest = fn bool(Type type, Type context);

<*
 The InterfaceList contains a heterogeneous set of types implementing an interface. anything placed in the
 list will shallowly copied in order to be stored as the interface. This means
 that the list will copy and free its elements.

 However, because we're getting interface values back when we pop, those operations
 need to take an allocator, as we can only copy then pop then return the copy.

 If we're not doing pop, then things are easier, since we can just hand over
 the existing value.
*>
struct InterfaceList (Printable)
{
	sz size;
	sz capacity;
	Allocator allocator;
	Type* entries;
}


<*
 Initialize the list. If not initialized then it will use the temp allocator
 when something is pushed to it.

 @param [&init] self : "The list"
 @param [&inout] allocator : "The allocator to use"
 @param initial_capacity : "The initial capacity to reserve, defaults to 16"
 @return "The list itself"

 @require initial_capacity >= 0 : "The initial capacity may not be negative"
 @require initial_capacity < sz::max / Type::size / 2 : "The initial capacity is too large"
*>
fn InterfaceList* InterfaceList.init(&self, Allocator allocator, sz initial_capacity = 16)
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
 @require initial_capacity < sz::max / Type::size / 2 : "The initial capacity is too large"
*>
fn InterfaceList* InterfaceList.tinit(&self, sz initial_capacity = 16)
{
	return self.init(tmem, initial_capacity) @inline;
}

<*
 @param [&in] self : "The list"
 @return "True if the list has an allocator, false otherwise"
 @pure
*>
fn bool InterfaceList.is_initialized(&self) @inline => self.allocator != null;

<*
 Push an element on the list by cloning it.

 @param [&inout] self : "The list"
 @param element : "The element to clone"

 @require $defined(Type t = &element) : "Element must implement the interface"
*>
macro void InterfaceList.push(&self, element)
{
	if (!self.allocator) self.allocator = tmem;
	interfacelist_append(self, alloc::clone(self.allocator, element));
}

<*
 Free a retained element removed using *_retained.

 @param [&in] self : "The list"
 @param element : "The element to free, which must have been allocated by this list"

 @require self.is_initialized() : "The list has no allocator"
*>
fn void InterfaceList.free_element(&self, Type element) @inline
{
	alloc::free(self.allocator, element.ptr);
}

<*
 Copy the last value, pop it and return the copy of it.

 @param [&inout] self : "The list"
 @param [&inout] allocator : "The allocator to use for copying"
 @return "A copy of the last value if it exists"
 @return? NO_MORE_ELEMENT : "If the list is empty"
*>
fn Type? InterfaceList.copy_pop(&self, Allocator allocator)
{
	if (!self.size) return NO_MORE_ELEMENT~;
	defer self.free_element(self.entries[self.size]);
	return (Type)alloc::clone_any(allocator, self.entries[--self.size]);
}

<*
 Copy the last value, pop it and return the copy of it.

 @param [&inout] self : "The list"
 @return "A temp copy of the last value if it exists"
 @return? NO_MORE_ELEMENT : "If the list is empty"
*>
fn Type? InterfaceList.tcopy_pop(&self) => self.copy_pop(tmem);

<*
 Pop the last value. It must later be released using `list.free_element()`.

 @param [&inout] self : "The list"
 @return "The last value if it exists"
 @return? NO_MORE_ELEMENT : "If the list is empty"
*>
fn Type? InterfaceList.pop_retained(&self)
{
	if (!self.size) return NO_MORE_ELEMENT~;
	return self.entries[--self.size];
}

<*
 Remove all elements in the list.

 @param [&inout] self : "The list"
*>
fn void InterfaceList.clear(&self)
{
	for (sz i = 0; i < self.size; i++)
	{
		self.free_element(self.entries[i]);
	}
	self.size = 0;
}

<*
 Pop the first value. It must later be released using `list.free_element()`.

 @param [&inout] self : "The list"
 @return "The first value if it exists"
 @return? NO_MORE_ELEMENT : "If the list is empty"
*>
fn Type? InterfaceList.pop_first_retained(&self)
{
	if (!self.size) return NO_MORE_ELEMENT~;
	Type first = self.entries[0];
	sz new_size = --self.size;
	self.entries[0:new_size] = self.entries[1:new_size];
	return first;
}

<*
 Copy the first value, pop it and return the copy of it.

 @param [&inout] self : "The list"
 @param [&inout] allocator : "The allocator to use for copying"
 @return "A copy of the first value if it exists"
 @return? NO_MORE_ELEMENT : "If the list is empty"
*>
fn Type? InterfaceList.copy_pop_first(&self, Allocator allocator)
{
	if (!self.size) return NO_MORE_ELEMENT~;
	defer self.remove_at(0);
	return (Type)alloc::clone_any(allocator, self.entries[0]);
}

<*
 Copy the first value, pop it and return the temp copy of it.

 @param [&inout] self : "The list"
 @return "A temp copy of the first value if it exists"
 @return? NO_MORE_ELEMENT : "If the list is empty"
*>
fn Type? InterfaceList.tcopy_pop_first(&self) => self.copy_pop_first(tmem);

<*
 Remove the element at the particular index.

 @param [&inout] self : "The list"
 @param index : "The index of the element to remove"

 @require index < self.size && index >= 0 : "The index is out of bounds"
*>
fn void InterfaceList.remove_at(&self, sz index)
{
	self.free_element(self.entries[index]);
	if (!--self.size || index == self.size) return;
	self.entries[index .. self.size - 1] = self.entries[index + 1 .. self.size];
}

<*
 Add all the elements in another InterfaceList.

 @param [&inout] self : "The list"
 @param [&in] other_list : "The list to add"
*>
fn void InterfaceList.add_all(&self, InterfaceList* other_list)
{
	if (!other_list.size) return;
	interfacelist_ensure_capacity(self, other_list.size);
	foreach (value : other_list)
	{
		self.entries[self.size++] = (Type)alloc::clone_any(self.allocator, value);
	}
}

<*
 Reverse the order of the elements in the list.

 @param [&inout] self : "The list"
*>
fn void InterfaceList.reverse(&self)
{
	if (self.size < 2) return;
	sz half = self.size / 2;
	sz end = self.size - 1;
	for (sz i = 0; i < half; i++)
	{
		self.swap(i, end - i);
	}
}

<*
 Return a view of the data as a slice.

 @param [&in] self : "The list"
 @return "The slice view"

 @pure
*>
fn Type[] InterfaceList.array_view(&self)
{
	return self.entries[:self.size];
}

<*
 Push an element to the front of the list.

 @param [&inout] self : "The list"
 @param value : "The value to push to the list"

 @require $defined(Type t = &value) : "Value must implement the interface"
*>
macro void InterfaceList.push_front(&self, value)
{
	self.insert_at(0, value);
}

<*
 Insert an element at a particular index.

 @param [&inout] self : "The list"
 @param index : "the index where the element should be inserted"
 @param type : "the value to insert"

 @require index <= self.size && index >= 0 : "The index is out of bounds"
 @require $defined(Type t = &type) : "Type must implement the interface"
*>
macro void InterfaceList.insert_at(&self, sz index, type)
{
	if (index == self.size)
	{
		self.push(type);
		return;
	}
	Type value = alloc::clone(self.allocator, type);
	interfacelist_insert_at(self, index, value);
}

<*
 Remove the last element in the list. The list may not be empty.

 @param [&inout] self : "The list"

 @require self.size > 0 : "The list was already empty"
*>
fn void InterfaceList.remove_last(&self)
{
	self.free_element(self.entries[--self.size]);
}

<*
 Remove the first element in the list, the list may not be empty.

 @param [&inout] self : "The list"

 @require self.size > 0 : "The list was already empty"
*>
fn void InterfaceList.remove_first(&self)
{
	self.remove_at(0);
}

<*
 Return the first element

 @param [&in] self : "The list"
 @return "The first element"
 @return? NO_MORE_ELEMENT : "If the list is empty"

 @pure
*>
fn Type? InterfaceList.first(&self) @inline
{
	return self.size ? self.entries[0] : NO_MORE_ELEMENT~;
}

<*
 Return the last element

 @param [&in] self : "The list"
 @return "The last element"
 @return? NO_MORE_ELEMENT : "If the list is empty"

 @pure
*>
fn Type? InterfaceList.last(&self) @inline
{
	return self.size ? self.entries[self.size - 1] : NO_MORE_ELEMENT~;
}

<*
 Return whether the list is empty.

 @param [&in] self : "The list"
 @return "True if the list is empty"

 @pure
*>
fn bool InterfaceList.is_empty(&self) @inline
{
	return !self.size;
}

<*
 Return the length of the list.

 @param [&in] self : "The list"
 @return "The number of elements in the list"

 @pure
*>
fn sz InterfaceList.len(&self) @operator(len) @inline
{
	return self.size;
}

<*
 Return an element in the list.

 @param [&in] self : "The list"
 @param index : "The index of the element to retrieve"
 @return "The element at the index"

 @require index < self.size && index >= 0 : "The index is out of bounds"
 @pure
*>
fn Type InterfaceList.get(&self, sz index) @inline @operator([])
{
	return self.entries[index];
}

<*
 Completely free and clear a list.

 @param [&inout] self : "The list"
*>
fn void InterfaceList.free(&self)
{
	if (!self.allocator) return;
	self.clear();
	alloc::free(self.allocator, self.entries);
	self.capacity = 0;
	self.entries = null;
}

<*
 Swap two elements in a list.

 @param [&inout] self : "The list"
 @param i : "Index of one of the elements"
 @param j : "Index of the other element"

 @require i < self.size && i >= 0 : "The first index is out of bounds"
 @require j < self.size && j >= 0 : "The second index is out of bounds"
*>
fn void InterfaceList.swap(&self, sz i, sz j)
{
	Type temp = self.entries[i];
	self.entries[i] = self.entries[j];
	self.entries[j] = temp;
}

<*
 Print the list to a formatter.

 @param [&in] self : "The list"
*>
fn sz? InterfaceList.to_format(&self, Formatter* formatter) @dynamic
{
	switch (self.size)
	{
		case 0:
			return formatter.print("[]")!;
		case 1:
			return formatter.printf("[%s]", self.entries[0])!;
		default:
			sz n = formatter.print("[")!;
			foreach (i, element : self.entries[:self.size])
			{
				if (i != 0) n += formatter.print(", ")!;
				n += formatter.printf("%s", element)!;
			}
			n += formatter.print("]")!;
			return n;
	}
}

<*
 Remove Type elements matching the predicate.

 @param [&inout] self : "The list"
 @param filter : "The function to determine if it should be removed or not, it may not modify the list"
 @return "The number of deleted elements"

 @require filter != null : "The function may not be null"
*>
fn sz InterfaceList.remove_if(&self, InterfacePredicate filter)
{
	return interfacelist_remove_if(self, filter, false);
}

<*
 Retain the elements matching the predicate.

 @param [&inout] self : "The list"
 @param selection : "The function to determine if it should be kept or not, it may not modify the list"
 @return "The number of deleted elements"

 @require selection != null : "The function may not be null"
*>
fn sz InterfaceList.retain_if(&self, InterfacePredicate selection)
{
	return interfacelist_remove_if(self, selection, true);
}

<*
 Remove Type elements matching the predicate.

 @param [&inout] self : "The list"
 @param filter : "The function to determine if it should be removed or not, it may not modify the list"
 @param context : "The context to the function"
 @return "The number of deleted elements"

 @require filter != null : "The function may not be null"
*>
fn sz InterfaceList.remove_using_test(&self, InterfaceTest filter, Type context)
{
	return interfacelist_remove_if(self, filter, false, context);
}

<*
 Retain Type elements matching the predicate.

 @param [&inout] self : "The list"
 @param selection : "The function to determine if it should be retained or not, it may not modify the list"
 @param context : "The context to the function"
 @return "The number of deleted elements"

 @require selection != null : "The function may not be null"
*>
fn sz InterfaceList.retain_using_test(&self, InterfaceTest selection, Type context)
{
	return interfacelist_remove_if(self, selection, true, context);
}

<*
 Reserve memory so that the capacity is at least `min_capacity`. Note that this is the total
 capacity, and not the number of elements to make room for.

 @param [&inout] self : "The list"
 @param min_capacity : "The min capacity to hold"

 @require min_capacity < sz::max / Type::size / 2 : "The capacity is too large"
*>
fn void InterfaceList.reserve(&self, sz min_capacity)
{
	if (min_capacity <= 0) return;
	if (self.capacity >= min_capacity) return;
	if (!self.allocator) self.allocator = tmem;
	min_capacity = math::next_power_of_2(min_capacity);
	self.entries = alloc::realloc(self.allocator, self.entries, Type::size * min_capacity);
	self.capacity = min_capacity;
}

<*
 Set the element at an index, freeing the previous element. Setting the element at the index
 just after the last one will push it.

 @param [&inout] self : "The list"
 @param index : "The index where to set the value."
 @param value : "The value to set"

 @require index <= self.size && index >= 0 : "Index out of range"
 @require $defined(Type t = &value) : "Value must implement the interface"
*>
macro void InterfaceList.set(&self, sz index, value)
{
	if (index == self.size)
	{
		self.push(value);
		return;
	}
	self.free_element(self.entries[index]);
	self.entries[index] = alloc::clone(self.allocator, value);
}

// -- private

fn void interfacelist_ensure_capacity(InterfaceList* self, sz added = 1) @inline @private
{
	sz new_size = self.size + added;
	if (self.capacity >= new_size) return;

	assert(new_size < sz::max / 2);
	sz new_capacity = self.capacity ? 2 * self.capacity : 16;
	while (new_capacity < new_size) new_capacity *= 2;
	self.reserve(new_capacity);
}

fn void interfacelist_append(InterfaceList* self, Type element) @local
{
	interfacelist_ensure_capacity(self);
	self.entries[self.size++] = element;
}

<*
 @param [&inout] self
 @require index <= self.size && index >= 0 : "Index out of range"
*>
fn void interfacelist_insert_at(InterfaceList* self, sz index, Type value) @local
{
	interfacelist_ensure_capacity(self);
	for (sz i = self.size; i > index; i--)
	{
		self.entries[i] = self.entries[i - 1];
	}
	self.size++;
	self.entries[index] = value;
}

macro sz interfacelist_remove_if(InterfaceList* self, filter, bool $invert, ctx = ...) @local
{
	sz size = self.size;
	sz write = 0;
	for (sz read = 0; read < size; read++)
	{
		$if $invert:
			bool keep = filter(self.entries[read], ...ctx);
		$else
			bool keep = !filter(self.entries[read], ...ctx);
		$endif
		if (keep)
		{
			@swap(self.entries[write], self.entries[read]);
			write++;
		}
	}
	foreach (element : self.entries[write:size - write]) self.free_element(element);
	self.size = write;
	return size - write;
}
