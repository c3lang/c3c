// Copyright (c) 2021-2024 Christoffer Lerno. All rights reserved.
// Use of self source code is governed by the MIT license
// a copy of which can be found in the LICENSE_STDLIB file.
module std::collections::linkedlist <Type>;
import std::io;

const ELEMENT_IS_EQUATABLE = types::is_equatable_type(Type);

struct Node
{
	Node* next;
	Node* prev;
	Type value;
}

struct LinkedList
{
	Allocator allocator;
	sz size;
	Node* _first;
	Node* _last;
}

fn sz? LinkedList.to_format(&self, Formatter* f) @dynamic
{
	sz len = f.print("{ ")!;
	for (Node* node = self._first; node != null; node = node.next)
	{
		len += f.printf(node.next ? "%s, " : "%s", node.value)!;
	}
	return len + f.print(" }");
}

<*
 Create a list with the given values.

 @param [&inout] allocator : "The allocator to use"
 @param #default_values : "The values to initialize the list with"
 @return "The new list"
*>
macro LinkedList @new(Allocator allocator, Type[] #default_values = {})
{
	LinkedList new_list;
	new_list.init(allocator);
	new_list.push_all(#default_values);
	return new_list;
}

<*
 Create a list with the given values, using the temp allocator.

 @param #default_values : "The values to initialize the list with"
 @return "The new list"
*>
macro LinkedList @tnew(Type[] #default_values = {})
{
	return @new(tmem, #default_values);
}

<*
 Initialize the list with the given allocator.

 @param [&init] self : "The list"
 @param [&inout] allocator : "The allocator to use"
 @return "The list itself"
*>
fn LinkedList* LinkedList.init(&self, Allocator allocator)
{
	*self = { .allocator = allocator };
	return self;
}

<*
 Initialize the list using the temp allocator.

 @param [&init] self : "The list"
 @return "The list itself"
*>
fn LinkedList* LinkedList.tinit(&self)
{
	return self.init(tmem) @inline;
}

<*
 @param [&in] self : "The list"
 @return "True if the list has an allocator, false otherwise"
 @pure
*>
fn bool LinkedList.is_initialized(&self) @inline => self.allocator != null;

<*
 @param [&in] self
 @require self.is_initialized()
*>
macro void linked_list_free_node(LinkedList* self, Node* node) @private
{
	$if Node::alignment > mem::DEFAULT_MEM_ALIGNMENT:
		alloc::free_aligned(self.allocator, node);
	$else
		alloc::free(self.allocator, node);
	$endif
}

macro Node* linked_list_alloc_node(LinkedList* self) @private
{
	if (!self.allocator) self.allocator = tmem;
	$if Node::alignment > mem::DEFAULT_MEM_ALIGNMENT:
		return alloc::alloc_aligned(self.allocator, Node)!!;
	$else
		return alloc::alloc(self.allocator, Node);
	$endif
}

<*
 Insert an element first in the list.

 @param [&inout] self : "The list"
 @param value : "The element to insert"
*>
fn void LinkedList.push_front(&self, Type value)
{
	Node *first = self._first;
	Node *new_node = linked_list_alloc_node(self);
	*new_node = { .next = first, .value = value };
	self._first = new_node;
	if (!first)
	{
		self._last = new_node;
	}
	else
	{
		first.prev = new_node;
	}
	self.size++;
}

<*
 Push multiple elements to the front of the LinkedList, using push_front repeatedly.
 This will reverse the ordering of the elements provided.
 { 2, 3 } -> push_front_all { 0, 1 } => { 1, 0, 2, 3 }
 Also see: LinkedList.prepend

 @param [&inout] self : "The list"
 @param [in] elements : "The elements to add"
*>
fn void LinkedList.push_front_all(&self, Type[] elements)
{
	foreach (v : elements) self.push_front(v);
}

<*
 Prepend the elements to the list. { 2, 3 } -> prepend { 0, 1 } => { 0, 1, 2, 3 }
 Also see: LinkedList.push_front_all.

 @param [&inout] self : "The list"
 @param [in] elements : "The elements to add"
*>
fn void LinkedList.prepend(&self, Type[] elements)
{
	foreach_r (v : elements) self.push_front(v);
}

<*
 Add an element last in the list.

 @param [&inout] self : "The list"
 @param value : "The element to add"
*>
fn void LinkedList.push(&self, Type value)
{
	Node *last = self._last;
	Node *new_node = linked_list_alloc_node(self);
	*new_node = { .prev = last, .value = value };
	self._last = new_node;
	if (!last)
	{
		self._first = new_node;
	}
	else
	{
		last.next = new_node;
	}
	self.size++;
}

<*
 Add the values of an array last in the list.

 @param [&inout] self : "The list"
 @param [in] value : "The values to add"
*>
fn void LinkedList.push_all(&self, Type[] value)
{
	foreach (v : value) self.push(v);
}

<*
 @param [&in] self : "The list"
 @return "The first element"
 @return? NO_MORE_ELEMENT : "If the list is empty"
 @pure
*>
fn Type? LinkedList.peek(&self) => self.first() @inline;
<*
 @param [&in] self : "The list"
 @return "The last element"
 @return? NO_MORE_ELEMENT : "If the list is empty"
 @pure
*>
fn Type? LinkedList.peek_last(&self) => self.last() @inline;

<*
 @param [&in] self : "The list"
 @return "The first element"
 @return? NO_MORE_ELEMENT : "If the list is empty"
 @pure
*>
fn Type? LinkedList.first(&self)
{
	if (!self._first) return NO_MORE_ELEMENT~;
	return self._first.value;
}

<*
 @param [&in] self : "The list"
 @return "The last element"
 @return? NO_MORE_ELEMENT : "If the list is empty"
 @pure
*>
fn Type? LinkedList.last(&self)
{
	if (!self._last) return NO_MORE_ELEMENT~;
	return self._last.value;
}

<*
 Free all elements. The list may be used again afterwards, with the same allocator.

 @param [&inout] self : "The list"
*>
fn void LinkedList.free(&self) => self.clear() @inline;

<*
 Remove and free all elements.

 @param [&inout] self : "The list"
*>
fn void LinkedList.clear(&self)
{
	for (Node* node = self._first; node != null;)
	{
		Node* next = node.next;
		linked_list_free_node(self, node);
		node = next;
	}
	self._first = null;
	self._last = null;
	self.size = 0;
}

<*
 @param [&in] self : "The list"
 @return "The number of elements in the list"
 @pure
*>
fn sz LinkedList.len(&self) @inline => self.size;

<*
 Find a node by stepping from the closest end of the list.

 @param [&in] self : "The list"
 @param index : "The index of the node"
 @return "The node at the index"

 @require index < self.size && index >= 0 : "Access out of bounds"
 @pure
*>
macro Node* LinkedList.node_at_index(&self, sz index)
{
	if (index * 2 >= self.size)
	{
		Node* node = self._last;
		index = self.size - index - 1;
		while (index--) node = node.prev;
		return node;
	}
	Node* node = self._first;
	while (index--) node = node.next;
	return node;
}

<*
 @param [&in] self : "The list"
 @param index : "The index of the element to retrieve"
 @return "The element at the index"

 @require index < self.size && index >= 0 : "Access out of bounds"
 @pure
*>
fn Type LinkedList.get(&self, sz index)
{
	return self.node_at_index(index).value;
}

<*
 @param [&in] self : "The list"
 @param index : "The index of the element"
 @return "A pointer to the element, valid until the element is removed"

 @require index < self.size && index >= 0 : "Access out of bounds"
 @pure
*>
fn Type* LinkedList.get_ref(&self, sz index)
{
	return &self.node_at_index(index).value;
}

<*
 @param [&inout] self : "The list"
 @param index : "The index of the element to set"
 @param element : "The new value"

 @require index < self.size && index >= 0 : "Access out of bounds"
*>
fn void LinkedList.set(&self, sz index, Type element)
{
	self.node_at_index(index).value = element;
}

<*
 @param [&in] self : "The list"
 @param t : "The value to search for"
 @return "The index of the first element equal to the value"
 @return? NOT_FOUND : "If the value is not in the list"
*>
fn sz? LinkedList.index_of(&self, Type t) @if(ELEMENT_IS_EQUATABLE)
{
	for (Node* node = self._first, sz i = 0; node != null; node = node.next, ++i)
	{
		if (equals(node.value, t)) return i;
	}
	return NOT_FOUND~;
}

<*
 @param [&in] self : "The list"
 @param t : "The value to search for"
 @return "The index of the last element equal to the value"
 @return? NOT_FOUND : "If the value is not in the list"
*>
fn sz? LinkedList.rindex_of(&self, Type t) @if(ELEMENT_IS_EQUATABLE)
{
	for (Node* node = self._last, sz i = self.size - 1; node != null; node = node.prev, --i)
	{
		if (equals(node.value, t)) return i;
		if (i == 0) break;
	}
	return NOT_FOUND~;
}


<*
 Remove the element at "index".

 @param [&inout] self : "The list"
 @param index : "The index of the element to remove"

 @require index < self.size && index >= 0 : "Index out of bounds"
*>
fn void LinkedList.remove_at(&self, sz index)
{
	linked_list_unlink(self, self.node_at_index(index));
}

<*
 Insert an element at "index".

 @param [&inout] self : "The list"
 @param index : "The index the element will have"
 @param element : "The element to insert"

 @require index <= self.size && index >= 0 : "Insert was out of bounds"
*>
fn void LinkedList.insert_at(&self, sz index, Type element)
{
	switch (index)
	{
		case 0:
			self.push_front(element);
		case self.size:
			self.push(element);
		default:
			linked_list_link_before(self, self.node_at_index(index), element);
	}
}

<*
 @param [&inout] l
 @require succ != null
*>
fn void linked_list_link_before(LinkedList* l, Node *succ, Type value) @private
{
	Node* pred = succ.prev;
	Node* new_node = linked_list_alloc_node(l);
	*new_node = { .prev = pred, .next = succ, .value = value };
	succ.prev = new_node;
	if (!pred)
	{
		l._first = new_node;
	}
	else
	{
		pred.next = new_node;
	}
	l.size++;
}

<*
 @param [&inout] l : "The list to unlink the first from"
 @require l._first != null
*>
fn void linked_list_unlink_first(LinkedList* l) @private
{
	Node* f = l._first;
	Node* next = f.next;
	linked_list_free_node(l, f);
	l._first = next;
	if (!next)
	{
		l._last = null;
	}
	else
	{
		next.prev = null;
	}
	l.size--;
}

<*
 Remove all elements equal to a value.

 @param [&inout] self : "The list"
 @param t : "The value to remove"
 @return "The number of removed elements"
*>
fn sz LinkedList.remove(&self, Type t) @if(ELEMENT_IS_EQUATABLE)
{
	sz start = self.size;
	Node* node = self._first;
	while (node)
	{
		switch
		{
			case equals(node.value, t):
				Node* next = node.next;
				linked_list_unlink(self, node);
				node = next;
			default:
				node = node.next;
		}
	}
	return start - self.size;
}

<*
 Remove the last element and return it.

 @param [&inout] self : "The list"
 @return "The removed element"
 @return? NO_MORE_ELEMENT : "If the list is empty"
*>
fn Type? LinkedList.pop(&self)
{
	if (!self._last) return NO_MORE_ELEMENT~;
	defer linked_list_unlink_last(self);
	return self._last.value;
}

<*
 @param [&in] self : "The list"
 @return "True if the list is empty"
 @pure
*>
fn bool LinkedList.is_empty(&self)
{
	return !self._first;
}

<*
 Remove the first element and return it.

 @param [&inout] self : "The list"
 @return "The removed element"
 @return? NO_MORE_ELEMENT : "If the list is empty"
*>
fn Type? LinkedList.pop_first(&self)
{
	if (!self._first) return NO_MORE_ELEMENT~;
	defer linked_list_unlink_first(self);
	return self._first.value;
}

<*
 Remove the last element.

 @param [&inout] self : "The list"
 @return? NO_MORE_ELEMENT : "If the list is empty"
*>
fn void? LinkedList.remove_last(&self) @maydiscard
{
	if (!self._first) return NO_MORE_ELEMENT~;
	linked_list_unlink_last(self);
}

<*
 Remove the first element.

 @param [&inout] self : "The list"
 @return? NO_MORE_ELEMENT : "If the list is empty"
*>
fn void? LinkedList.remove_first(&self) @maydiscard
{
	if (!self._first) return NO_MORE_ELEMENT~;
	linked_list_unlink_first(self);
}


<*
 Remove the first element equal to a value.

 @param [&inout] self : "The list"
 @param t : "The value to remove"
 @return "True if the value was found"
*>
fn bool LinkedList.remove_first_match(&self, Type t) @if(ELEMENT_IS_EQUATABLE)
{
	for (Node* node = self._first; node != null; node = node.next)
	{
		if (equals(node.value, t))
		{
			linked_list_unlink(self, node);
			return true;
		}
	}
	return false;
}

<*
 Remove the last element equal to a value.

 @param [&inout] self : "The list"
 @param t : "The value to remove"
 @return "True if the value was found"
*>
fn bool LinkedList.remove_last_match(&self, Type t)  @if(ELEMENT_IS_EQUATABLE)
{
	for (Node* node = self._last; node != null; node = node.prev)
	{
		if (equals(node.value, t))
		{
			linked_list_unlink(self, node);
			return true;
		}
	}
	return false;
}
<*
 @param [&inout] self : "The list to unlink the last from"
 @require self._last != null
*>
fn void linked_list_unlink_last(LinkedList* self) @inline @private
{
	Node* l = self._last;
	Node* prev = l.prev;
	self._last = prev;
	linked_list_free_node(self, l);
	if (!prev)
	{
		self._first = null;
	}
	else
	{
		prev.next = null;
	}
	self.size--;
}

<*
 @require x != null
*>
fn void linked_list_unlink(LinkedList* self, Node* x) @private
{
	Node* next = x.next;
	Node* prev = x.prev;
	if (!prev)
	{
		self._first = next;
	}
	else
	{
		prev.next = next;
	}
	if (!next)
	{
		self._last = prev;
	}
	else
	{
		next.prev = prev;
	}
	linked_list_free_node(self, x);
	self.size--;
}


<*
 @param [&in] self : "The list"
 @param other : "The list to compare with"
 @return "True if the lists have the same length and equal elements"
*>
macro bool LinkedList.eq(&self, LinkedList other) @operator(==) @if(ELEMENT_IS_EQUATABLE)
{
	Node* node1 = self._first;
	Node* node2 = other._first;
	while (true)
	{
		if (!node1) return node2 == null;
		if (!node2) return false;
		if (!equals(node1.value, node2.value)) return false;
		node1 = node1.next;
		node2 = node2.next;
	}
}

<*
 Get a view of the list which can be indexed and used with foreach. It remembers its last
 position, so accessing elements in order is fast. It is only valid until the list is modified.

 @param [&in] self : "The list"
 @return "The view"

 @pure
*>
fn LinkedListArrayView LinkedList.array_view(&self)
{
	return { .list = self, .current_node = self._first };
}


struct LinkedListArrayView
{
	LinkedList* list;
	Node* current_node;
	sz current_index;
}

<*
 @param [&in] self : "The view"
 @return "The number of elements in the list"
 @pure
*>
fn sz LinkedListArrayView.len(&self) @operator(len) => self.list.size;

<*
 @param [&inout] self : "The view"
 @param index : "The index of the element to retrieve"
 @return "The element at the index"

 @require index < self.list.size && index >= 0 : "Access out of bounds"
*>
fn Type LinkedListArrayView.get(&self, sz index) @operator([])
{
	return *self.get_ref(index);
}

<*
 @param [&inout] self : "The view"
 @param index : "The index of the element"
 @return "A pointer to the element, valid until the element is removed"

 @require index < self.list.size && index >= 0 : "Access out of bounds"
*>
fn Type* LinkedListArrayView.get_ref(&self, sz index) @operator(&[])
{
	if (index == self.list.size - 1)
	{
		self.current_node = self.list._last;
		self.current_index = index;
	}

	while (self.current_index != index)
	{
		switch
		{
			case index < self.current_index:   // reverse iteration
				self.current_node = self.current_node.prev;
				self.current_index--;
			case index > self.current_index:
				self.current_node = self.current_node.next;
				self.current_index++;
		}
	}

	return &self.current_node.value;
}
