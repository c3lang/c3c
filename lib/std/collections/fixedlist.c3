// Copyright (c) 2021-2026 Christoffer Lerno. All rights reserved.
// Use of self source code is governed by the MIT license
// a copy of which can be found in the LICENSE_STDLIB file.
<*
 @require MAX_SIZE >= 1 : `The size must be at least 1 element big.`
*>
module std::collections::fixedlist <Type, MAX_SIZE>;
import std::io, std::math, std::collections::list_common;

alias ElementPredicate = fn bool(Type *type);
alias ElementTest = fn bool(Type *type, any context);
const ELEMENT_IS_EQUATABLE = types::is_equatable_type(Type);
const ELEMENT_IS_POINTER = Type::kind == POINTER;
macro bool type_is_overaligned() => Type::alignment > mem::DEFAULT_MEM_ALIGNMENT;

struct FixedList (Printable)
{
	sz size;
	Type[MAX_SIZE] entries;
}

fn sz? FixedList.to_format(&self, Formatter* formatter) @dynamic
{
	return formatter.printf("%s", self.entries[:self.size]);
}

<*
 @param [&in] self : "The list"
 @return "True if no more elements fit"

 @pure
*>
fn bool FixedList.is_full(&self) @inline => self.size == MAX_SIZE;

<*
 Try to add an element last in the list.

 @param [&inout] self : "The list"
 @param element : "The element to add"
 @return? mem::OUT_OF_MEMORY : "If the list is full"
*>
fn void? FixedList.push_try(&self, Type element) @inline
{
	if (self.is_full()) return mem::OUT_OF_MEMORY~;
	self.entries[self.size++] = element;
}

<*
 Add an element last in the list.

 @param [&inout] self : "The list"
 @param element : "The element to add"

 @require self.size < MAX_SIZE : "The list is full"
*>
fn void FixedList.push(&self, Type element) @inline
{
	self.entries[self.size++] = element;
}

<*
 Remove the last element and return it.

 @param [&inout] self : "The list"
 @return "The removed element"
 @return? NO_MORE_ELEMENT : "If the list is empty"
*>
fn Type? FixedList.pop(&self)
{
	if (!self.size) return NO_MORE_ELEMENT~;
	return self.entries[--self.size];
}

<*
 Remove all elements.

 @param [&inout] self : "The list"
*>
fn void FixedList.clear(&self)
{
	self.size = 0;
}

<*
 Remove the first element and return it.

 @param [&inout] self : "The list"
 @return "The removed element"
 @return? NO_MORE_ELEMENT : "If the list is empty"
*>
fn Type? FixedList.pop_first(&self)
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
fn void FixedList.remove_at(&self, sz index)
{
	if (!--self.size || index == self.size) return;
	self.entries[index .. self.size - 1] = self.entries[index + 1 .. self.size];
}

<*
 Removes an element at "index" by copying the last element to this slot and reducing
 the length by 1.

 @param [&inout] self : "The list"
 @param index : "The index of the element to remove"

 @require index < self.size && index >= 0 : "Index out of bounds"
*>
fn void FixedList.remove_unordered_at(&self, sz index)
{
	sz new_size = --self.size;
	if (!new_size || index == new_size) return;
	self.entries[index] = self.entries[new_size];
}
<*
 Add all elements of another list last in this list.

 @param [&inout] self : "The list"
 @param [&in] other_list : "The list to add the elements from"

 @require other_list.size + self.size <= MAX_SIZE : "The elements do not fit"
*>
fn void FixedList.add_all(&self, FixedList* other_list)
{
	if (!other_list.size) return;
	foreach (&value : other_list)
	{
		self.entries[self.size++] = *value;
	}
}

<*
 Add as many elements as possible from another list.

 @param [&inout] self : "The list"
 @param [&in] other_list : "The list to add the elements from"
 @return "The number of elements that did not fit"
*>
fn sz FixedList.add_all_to_limit(&self, FixedList* other_list)
{
	return self.push_all_to_limit(other_list.array_view());
}


<*
 Add as many values from an array as possible.

 @param [&inout] self : "The list"
 @param [in] array : "The values to add"
 @return "The number of values that did not fit"
*>
fn sz FixedList.push_all_to_limit(&self, Type[] array)
{
	if (!array.len) return 0;
	foreach (i, &value : array)
	{
		if (self.is_full()) return array.len - i;
		self.entries[self.size++] = *value;
	}
	return 0;
}


<*
 Add the values of an array to this list.

 @param [&inout] self : "The list"
 @param [in] array : "The values to add"

 @require array.len + self.size <= MAX_SIZE : "The values do not fit"
 @ensure self.size >= array.len
*>
fn void FixedList.push_all(&self, Type[] array)
{
	if (!array.len) return;
	foreach (&value : array)
	{
		self.entries[self.size++] = *value;
	}
}


<*
 Copy the elements to a new array.

 IMPORTANT The returned array must be freed using free_aligned.

 @param [&in] self : "The list"
 @param [&inout] allocator : "The allocator to use for the array"
 @return "The new array"
*>
fn Type[] FixedList.to_aligned_array(&self, Allocator allocator)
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
macro Type[] FixedList.to_array(&self, Allocator allocator)
{
	return list_common::list_to_array(Type, self, allocator);
}

<*
 Copy the elements to a new array allocated with the temp allocator.

 @param [&in] self : "The list"
 @return "The new array"
*>
fn Type[] FixedList.to_tarray(&self)
{
	$if type_is_overaligned():
	return self.to_aligned_array(tmem);
	$else
	return self.to_array(tmem);
	$endif;
}

<*
 Reverse the elements in a list.

 @param [&inout] self : "The list"
*>
fn void FixedList.reverse(&self)
{
	list_common::list_reverse(self);
}

<*
 Get the elements as a slice, which points into the list itself.

 @param [&in] self : "The list"
 @return "A slice of the elements in the list"

 @pure
*>
fn Type[] FixedList.array_view(&self)
{
	return self.entries[:self.size];
}

<*
 Insert an element first in the list.

 @param [&inout] self : "The list"
 @param type : "The element to insert"

 @require self.size < MAX_SIZE : "The list is full"
*>
fn void FixedList.push_front(&self, Type type) @inline
{
	self.insert_at(0, type);
}

<*
 Try to insert an element first in the list.

 @param [&inout] self : "The list"
 @param type : "The element to insert"
 @return? mem::OUT_OF_MEMORY : "If the list is full"
*>
fn void? FixedList.push_front_try(&self, Type type) @inline
{
	return self.insert_at_try(0, type);
}

<*
 Try to insert an element at "index", moving the elements from that index one step towards the end.

 @param [&inout] self : "The list"
 @param index : "The index the element will have"
 @param value : "The element to insert"
 @return? mem::OUT_OF_MEMORY : "If the list is full"

 @require index <= self.size && index >= 0 : "Insert was out of bounds"
*>
fn void? FixedList.insert_at_try(&self, sz index, Type value)
{
	if (self.is_full()) return mem::OUT_OF_MEMORY~;
	self.insert_at(index, value);
}

<*
 Insert an element at "index", moving the elements from that index one step towards the end.

 @param [&inout] self : "The list"
 @param index : "The index the element will have"
 @param type : "The element to insert"

 @require self.size < MAX_SIZE : "The list is full"
 @require index <= self.size && index >= 0 : "Insert was out of bounds"
*>
fn void FixedList.insert_at(&self, sz index, Type type)
{
	for (sz i = self.size; i > index; i--)
	{
		self.entries[i] = self.entries[i - 1];
	}
	self.size++;
	self.entries[index] = type;
}

<*
 @param [&inout] self : "The list"
 @param index : "The index of the element to set"
 @param type : "The new value"

 @require index < self.size && index >= 0 : "Index out of bounds"
*>
fn void FixedList.set_at(&self, sz index, Type type)
{
	self.entries[index] = type;
}

<*
 Remove the last element.

 @param [&inout] self : "The list"
 @return? NO_MORE_ELEMENT : "If the list is empty"
*>
fn void? FixedList.remove_last(&self) @maydiscard
{
	if (!self.size) return NO_MORE_ELEMENT~;
	self.size--;
}

<*
 Remove the first element, preserving the order of the rest.

 @param [&inout] self : "The list"
 @return? NO_MORE_ELEMENT : "If the list is empty"
*>
fn void? FixedList.remove_first(&self) @maydiscard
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
fn Type? FixedList.first(&self)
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
fn Type? FixedList.last(&self)
{
	if (!self.size) return NO_MORE_ELEMENT~;
	return self.entries[self.size - 1];
}

<*
 @param [&in] self : "The list"
 @return "True if the list is empty"
 @pure
*>
fn bool FixedList.is_empty(&self) @inline
{
	return !self.size;
}

<*
 @param [&in] self : "The list"
 @return "The size in bytes of the elements in the list"
 @pure
*>
fn sz FixedList.byte_size(&self) @inline
{
	return Type::size * self.size;
}

<*
 @param [&in] self : "The list"
 @return "The number of elements in the list"
 @pure
*>
fn sz FixedList.len(&self) @operator(len) @inline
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
fn Type FixedList.get(&self, sz index) @inline
{
	return self.entries[index];
}

<*
 Swap two elements.

 @param [&inout] self : "The list"
 @param i : "The index of one of the elements"
 @param j : "The index of the other element"

 @require i < self.size && i >= 0 : "The first index is out of bounds"
 @require j < self.size && j >= 0 : "The second index is out of bounds"
*>
fn void FixedList.swap(&self, sz i, sz j)
{
	@swap(self.entries[i], self.entries[j]);
}

<*
 @param [&inout] self : "The list"
 @param filter : "The function to determine if it should be removed or not, it may not access the list"
 @return "The number of deleted elements"

 @require filter != null : "The function may not be null"
*>
fn sz FixedList.remove_if(&self, ElementPredicate filter)
{
	return list_common::list_remove_if(self, filter, false);
}

<*
 @param [&inout] self : "The list"
 @param selection : "The function to determine if it should be kept or not, it may not access the list"
 @return "The number of deleted elements"

 @require selection != null : "The function may not be null"
*>
fn sz FixedList.retain_if(&self, ElementPredicate selection)
{
	return list_common::list_remove_if(self, selection, true);
}

<*
 @param [&inout] self : "The list"
 @param filter : "The function to determine if it should be removed or not, it may not access the list"
 @param context : "The context to pass to the function"
 @return "The number of deleted elements"

 @require filter != null : "The function may not be null"
*>
fn sz FixedList.remove_using_test(&self, ElementTest filter, any context)
{
	return list_common::list_remove_if(self, filter, false, context);
}

<*
 @param [&inout] self : "The list"
 @param filter : "The function to determine if it should be kept or not, it may not access the list"
 @param context : "The context to pass to the function"
 @return "The number of deleted elements"

 @require filter != null : "The function may not be null"
*>
fn sz FixedList.retain_using_test(&self, ElementTest filter, any context)
{
	return list_common::list_remove_if(self, filter, true, context);
}


<*
 @param [&in] self : "The list"
 @param index : "The index of the element to retrieve"
 @return "The element at the index"

 @require index < self.size && index >= 0 : "Access out of bounds"
 @pure
*>
macro Type FixedList.@item_at(&self, sz index) @operator([])
{
	return self.entries[index];
}

<*
 @param [&in] self : "The list"
 @param index : "The index of the element"
 @return "A pointer to the element in the list"

 @require index < self.size && index >= 0 : "Access out of bounds"
 @pure
*>
fn Type* FixedList.get_ref(&self, sz index) @operator(&[]) @inline
{
	return &self.entries[index];
}

<*
 @param [&inout] self : "The list"
 @param index : "The index of the element to set"
 @param value : "The new value"

 @require index < self.size && index >= 0 : "Access out of bounds"
*>
fn void FixedList.set(&self, sz index, Type value) @operator([]=)
{
	self.entries[index] = value;
}


// Functions for equatable types
<*
 @param [&in] self : "The list"
 @param type : "The value to search for"
 @return "The index of the first element equal to the value"
 @return? NOT_FOUND : "If the value is not in the list"
*>
fn sz? FixedList.index_of(&self, Type type) @if(ELEMENT_IS_EQUATABLE)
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
fn sz? FixedList.rindex_of(&self, Type type) @if(ELEMENT_IS_EQUATABLE)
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
fn bool FixedList.equals(&self, FixedList other_list) @if(ELEMENT_IS_EQUATABLE)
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
fn bool FixedList.contains(&self, Type value) @if(ELEMENT_IS_EQUATABLE)
{
	foreach (i, v : self)
	{
		if (equals(v, value)) return true;
	}
	return false;
}

<*
 @param [&inout] self : "The list to remove elements from"
 @param value : "The value to remove"
 @return "true if the value was found"
*>
fn bool FixedList.remove_last_item(&self, Type value) @if(ELEMENT_IS_EQUATABLE)
{
	return @ok(self.remove_at(self.rindex_of(value)));
}

<*
 @param [&inout] self : "The list to remove elements from"
 @param value : "The value to remove"
 @return "true if the value was found"
*>
fn bool FixedList.remove_first_item(&self, Type value) @if(ELEMENT_IS_EQUATABLE)
{
	return @ok(self.remove_at(self.index_of(value)));
}

<*
 @param [&inout] self : "The list to remove elements from"
 @param value : "The value to remove"
 @return "the number of deleted elements."
*>
fn sz FixedList.remove_item(&self, Type value) @if(ELEMENT_IS_EQUATABLE)
{
	return list_common::list_remove_item(self, value);
}



<*
 Remove all elements equal to any element in another list.

 @param [&inout] self : "The list"
 @param [&in] other_list : "The list with the values to remove"

 @require other_list != self : "A list may not be removed from itself"
*>
fn void FixedList.remove_all_from(&self, FixedList* other_list) @if(ELEMENT_IS_EQUATABLE)
{
	if (!other_list.size) return;
	foreach (v : other_list) self.remove_item(v);
}

<*
 @param [&in] self : "The list"
 @return "The number of non-null values in the list"
 @pure
*>
fn sz FixedList.compact_count(&self) @if(ELEMENT_IS_POINTER)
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
fn sz FixedList.compact(&self) @if(ELEMENT_IS_POINTER)
{
	return list_common::list_compact(self);
}
