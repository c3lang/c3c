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

macro LinkedList @new(Allocator allocator, Type[] #default_values = {})
{
	LinkedList new_list;
	new_list.init(allocator);
	new_list.push_all(#default_values);
	return new_list;
}

macro LinkedList @tnew(Type[] #default_values = {})
{
	return @new(tmem, #default_values);
}

<*
 @param [&inout] allocator : "The allocator to use"
 @return "the initialized list"
*>
fn LinkedList* LinkedList.init(&self, Allocator allocator)
{
	*self = { .allocator = allocator };
	return self;
}

fn LinkedList* LinkedList.tinit(&self)
{
	return self.init(tmem) @inline;
}

fn bool LinkedList.is_initialized(&self) @inline => self.allocator != null;

<*
 @param [&in] self
 @require self.is_initialized()
*>
macro void linked_list_free_node(LinkedList* self, Node* node) @private
{
	alloc::free(self.allocator, node);
}

macro Node* linked_list_alloc_node(LinkedList* self) @private
{
	if (!self.allocator) self.allocator = tmem;
	return alloc::alloc(self.allocator, Node);
}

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

 @param [in] elements
*>
fn void LinkedList.push_front_all(&self, Type[] elements)
{
	foreach (v : elements) self.push_front(v);
}

<*
 Prepend the elements to the queue. { 2, 3 } -> prepend { 0, 1 } => { 0, 1, 2, 3 }
 Also see: LinkedList.push_front_all.

 @param [in] elements
*>
fn void LinkedList.prepend(&self, Type[] elements)
{
	foreach_r (v : elements) self.push_front(v);
}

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

fn void LinkedList.push_all(&self, Type[] value)
{
	foreach (v : value) self.push(v);
}

fn Type? LinkedList.peek(&self) => self.first() @inline;
fn Type? LinkedList.peek_last(&self) => self.last() @inline;

fn Type? LinkedList.first(&self)
{
	if (!self._first) return NO_MORE_ELEMENT~;
	return self._first.value;
}

fn Type? LinkedList.last(&self)
{
	if (!self._last) return NO_MORE_ELEMENT~;
	return self._last.value;
}

fn void LinkedList.free(&self) => self.clear() @inline;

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

fn sz LinkedList.len(&self) @inline => self.size;

<*
 @require index < self.size && index >= 0 : "Index out of bounds"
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
 @require index < self.size && index >= 0 : "Index out of bounds"
*>
fn Type LinkedList.get(&self, sz index)
{
	return self.node_at_index(index).value;
}

<*
 @require index < self.size && index >= 0 : "Index out of bounds"
*>
fn Type* LinkedList.get_ref(&self, sz index)
{
	return &self.node_at_index(index).value;
}

<*
 @require index < self.size && index >= 0 : "Index out of bounds"
*>
fn void LinkedList.set(&self, sz index, Type element)
{
	self.node_at_index(index).value = element;
}

fn sz? LinkedList.index_of(&self, Type t) @if(ELEMENT_IS_EQUATABLE)
{
	for (Node* node = self._first, sz i = 0; node != null; node = node.next, ++i)
	{
		if (node.value == t) return i;
	}
	return NOT_FOUND~;
}

fn sz? LinkedList.rindex_of(&self, Type t) @if(ELEMENT_IS_EQUATABLE)
{
	for (Node* node = self._last, sz i = self.size - 1; node != null; node = node.prev, --i)
	{
		if (node.value == t) return i;
		if (i == 0) break;
	}
	return NOT_FOUND~;
}


<*
 @require index < self.size && index >= 0 : "Index out of bounds"
*>
fn void LinkedList.remove_at(&self, sz index)
{
	linked_list_unlink(self, self.node_at_index(index));
}

<*
 @require index <= self.size && index >= 0 : "Index out of bounds"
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

fn Type? LinkedList.pop(&self)
{
	if (!self._last) return NO_MORE_ELEMENT~;
	defer linked_list_unlink_last(self);
	return self._last.value;
}

fn bool LinkedList.is_empty(&self)
{
	return !self._first;
}

fn Type? LinkedList.pop_first(&self)
{
	if (!self._first) return NO_MORE_ELEMENT~;
	defer linked_list_unlink_first(self);
	return self._first.value;
}

fn void? LinkedList.remove_last(&self) @maydiscard
{
	if (!self._first) return NO_MORE_ELEMENT~;
	linked_list_unlink_last(self);
}

fn void? LinkedList.remove_first(&self) @maydiscard
{
	if (!self._first) return NO_MORE_ELEMENT~;
	linked_list_unlink_first(self);
}


fn bool LinkedList.remove_first_match(&self, Type t) @if(ELEMENT_IS_EQUATABLE)
{
	for (Node* node = self._first; node != null; node = node.next)
	{
		if (node.value == t)
		{
			linked_list_unlink(self, node);
			return true;
		}
	}
	return false;
}

fn bool LinkedList.remove_last_match(&self, Type t)  @if(ELEMENT_IS_EQUATABLE)
{
	for (Node* node = self._last; node != null; node = node.prev)
	{
		if (node.value == t)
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


macro bool LinkedList.eq(&self, LinkedList other) @operator(==) @if(ELEMENT_IS_EQUATABLE)
{
	Node* node1 = self._first;
	Node* node2 = other._first;
	while (true)
	{
		if (!node1) return node2 == null;
		if (!node2) return false;
		if (node1.value != node2.value) return false;
		node1 = node1.next;
		node2 = node2.next;
	}
}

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

fn sz LinkedListArrayView.len(&self) @operator(len) => self.list.size;

<*
 @require index < self.list.size && index >= 0 : "Index out of bounds"
*>
fn Type LinkedListArrayView.get(&self, sz index) @operator([])
{
	return *self.get_ref(index);
}

<*
 @require index < self.list.size && index >= 0 : "Index out of bounds"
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
