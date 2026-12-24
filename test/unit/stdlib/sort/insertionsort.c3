module sort_test @test;
import std::sort;
import sort::check;
import std::collections::list;

fn void insertionsort()
{
    int[][] tcases = {
        {},
        {10, 3},
        {3, 2, 1},
        {1, 2, 3},
        {2, 1, 3},
    };

    foreach (tc : tcases)
    {
        sort::insertionsort(tc);
        assert(check::int_ascending_sort(tc));
    }
}

fn void insertionsort_with_ref()
{
    int[][] tcases = {
        {},
        {10, 3},
        {3, 2, 1},
        {1, 2, 3},
        {2, 1, 3},
    };

    foreach (tc : tcases)
    {
        sort::insertionsort(tc, &sort::cmp_int_ref);
        assert(check::int_ascending_sort(tc));
    }
}

fn void insertionsort_with_value()
{
    int[][] tcases = {
        {},
        {10, 3},
        {3, 2, 1},
        {1, 2, 3},
        {2, 1, 3},
    };

    foreach (tc : tcases)
    {
        sort::insertionsort(tc, &sort::cmp_int_value);
        assert(check::int_ascending_sort(tc));
    }
}

fn void insertionsort_with_array()
{
	int[*] a = { 4, 8, 100, 1, 2 };
	sort::insertionsort(&a);
	assert(a == { 1, 2, 4, 8, 100 });
}

fn void insertionsort_with_lambda()
{
    int[][] tcases = {
        {},
        {10, 3},
        {3, 2, 1},
        {1, 2, 3},
        {2, 1, 3},
    };

    foreach (tc : tcases)
    {
        sort::insertionsort(tc, fn int(int a, int b) => a - b);
        assert(check::int_ascending_sort(tc));
    }
}

alias InsertionSortTestList = List{int};

fn void insertionsort_list()
{
    InsertionSortTestList list;
    list.push_all({ 2, 1, 3});
    sort::insertionsort(&list, &sort::cmp_int_value);
    assert(check::int_ascending_sort(list.array_view()));
}

// Can only be read and written by value, as there is no `&[]`.
struct ValueOnlyList
{
	int[5] values;
}
fn int ValueOnlyList.get(&self, sz i) @operator([]) => self.values[i];
fn void ValueOnlyList.set(&self, sz i, int value) @operator([]=) => self.values[i] = value;
fn sz ValueOnlyList.len(&self) @operator(len) => 5;

fn void insertionsort_list_without_ref()
{
	ValueOnlyList list = { { 4, 8, 100, 1, 2 } };
	sort::insertionsort(&list);
	assert(list.values == { 1, 2, 4, 8, 100 });
}

fn void insertionsort_list_without_ref_with_value()
{
	ValueOnlyList list = { { 4, 8, 100, 1, 2 } };
	sort::insertionsort(&list, fn int(int a, int b) => b - a);
	assert(list.values == { 100, 8, 4, 2, 1 });
}

fn void insertionsort_list_without_ref_with_context()
{
	ValueOnlyList list = { { 4, 8, 100, 1, 2 } };
	sort::insertionsort(&list, fn int(int a, int b, int sign) => (a - b) * sign, -1);
	assert(list.values == { 100, 8, 4, 2, 1 });
}

fn void mergesort_and_quicksort_list_without_ref()
{
	ValueOnlyList list = { { 4, 8, 100, 1, 2 } };
	sort::mergesort(&list);
	assert(list.values == { 1, 2, 4, 8, 100 });
	list = { { 4, 8, 100, 1, 2 } };
	sort::quicksort(&list);
	assert(list.values == { 1, 2, 4, 8, 100 });
}

fn void is_sorted_list_without_ref()
{
	ValueOnlyList list = { { 1, 2, 4, 8, 100 } };
	assert(sort::is_sorted(&list, fn int(int* a, int* b) => *a - *b));
	list = { { 1, 4, 2, 8, 100 } };
	assert(!sort::is_sorted(&list, fn int(int* a, int* b) => *a - *b));
}

fn void countingsort_list_without_ref()
{
	ValueOnlyList list = { { 4, 8, 100, 1, 2 } };
	sort::countingsort(&list, fn uint(int a) => (uint)a);
	assert(list.values == { 1, 2, 4, 8, 100 });
	list = { { 4, 8, 100, 1, 2 } };
	sort::countingsort(&list, fn uint(int* a) => (uint)*a);
	assert(list.values == { 1, 2, 4, 8, 100 });
}

struct OveralignedElement @align(128)
{
	int key;
}

fn void sort_overaligned_elements()
{
	OveralignedElement[3] list = { { 3 }, { 1 }, { 2 } };
	sort::mergesort(list[..], fn int(OveralignedElement* a, OveralignedElement* b) => a.key - b.key);
	foreach (i, &e : list) assert(e.key == i + 1);
}

module sort::check;

fn bool int_ascending_sort(int[] list)
{
    int prev = int::min;
    foreach (x : list)
    {
        if (prev > x) return false;
        prev = x;
    }
    return true;
}
