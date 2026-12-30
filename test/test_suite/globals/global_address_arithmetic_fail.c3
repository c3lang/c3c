// #opt: --use-stdlib=no
// #opt: --no-entry
module test;
int g;
int[4] arr;
int*[2] ptrs = { &arr[1], &arr[0] };
struct Foo
{
	uptr x;
	int y;
}
bitstruct Tag : ulong
{
	ulong addr : 0..59;
	ulong tag : 60..63;
}
struct Bar
{
	int x;
	bitstruct : ulong
	{
		ulong addr : 0..59;
		ulong tag : 60..63;
	}
}

uint128 a1 = (uint128)(uptr)&g; // #error: must be a constant value
int128 a2 = (int128)(iptr)&g; // #error: must be a constant value
uint128 a3 = (uint128)&g; // #error: must be a constant value
uptr b1 = -(uptr)&g; // #error: must be a constant value
uptr c1 = ~(uptr)&g; // #error: must be a constant value
uptr c2 = ~(uptr)&main; // #error: must be a constant value
char e1 = (char)(uptr)&g; // #error: must be a constant value
ushort e2 = (ushort)(iptr)&g; // #error: must be a constant value
char[2] e3 = { (char)(uptr)&g, 1 }; // #error: must be a constant value
uptr[2] d1 = { ~(uptr)&g, 1 }; // #error: must be a constant value
Foo d2 = { -(uptr)&g, 1 }; // #error: must be a constant value
uptr f1 = -(-(uptr)&g); // #error: must be a constant value
uptr f2 = ~~(uptr)&g; // #error: must be a constant value
iptr h1 = (iptr)&arr[1] - (iptr)&arr[0]; // #error: must be a constant value
uptr h2 = (uptr)&arr[1] - (uptr)&arr[0]; // #error: must be a constant value
sz h3 = &arr[1] - &g; // #error: must be a constant value
iptr h4 = (iptr)&g + (iptr)&arr; // #error: must be a constant value
uptr h5 = 4 - (uptr)&g; // #error: must be a constant value
sz h6 = (&ptrs[0])[0] - (&ptrs[0])[1]; // #error: must be a constant value
int* h7 = (&ptrs[0])[1]; // #error: must be a constant value
uptr[<2>] i1 = -(uptr[<2>]){ (uptr)&g, 1 }; // #error: must be a constant value
uint128[<2>] i2 = (uint128[<2>])(uptr[<2>]){ (uptr)&g, 1 }; // #error: must be a constant value
uint[2] i3 = (uint[2])(uint[<2>])(uptr[<2>]){ (uptr)&g, 1 }; // #error: must be a constant value
int*[<2>] i4 = (int*[<2>]){ &g, &arr[1] } + 1; // #error: must be a constant value
float[<2>] i5 = (float[<2>])(uptr[<2>]){ (uptr)&g, 1 }; // #error: must be a constant value
bool[<2>] i6 = (bool[<2>])(uptr[<2>])(uptr[2]){ (uptr)&g, 1 }; // #error: must be a constant value
bool i7 = (uptr[<2>]){ (uptr)&g, 1 } == (uptr[<2>]){ (uptr)&arr, 1 }; // #error: must be a constant value
Tag j1 = { .addr = (ulong)(uptr)&g, .tag = 1 }; // #error: must be a constant value
Tag j2 = (Tag)(ulong)(uptr)&g; // #error: must be a constant value
Bar j3 = { .addr = (ulong)(uptr)&g, .tag = 1 }; // #error: must be a constant value

uptr ok1 = (uptr)&g;
uptr[2] ok2 = { (uptr)&g, 1 };
int[<4>] ok3 = -(int[<4>])1;
int[<4>] ok4 = ~(int[<4>])1;
long[<4>] ok5 = (long[<4>])(int[<4>])1;
long[<2>] ok6 = -(int[<2>]){ 1, 2 };
uptr ok7 = (uptr)&g + 4;
uptr ok8 = (uptr)&g - 4;
uptr ok9 = 4 + (uptr)&g;
iptr ok10 = (iptr)&arr[1] + 4;
sz ok11 = &arr[1] - &arr[0];
sz ok12 = (&arr[0] - &arr[3]) * 2;
int* ok13 = &arr[&arr[2] - &arr[0]];
uptr[<2>] ok14 = { (uptr)&g, 1 };
bool[<2>] i8 = (bool[<2>])(int*[<2>]){ &arr[1], null }; // #error: must be a constant value
const int[] SA = &arr;
int k2 = SA[1]; // #error: must be a constant value
const any AA = &g;
typeid k1 = AA.type; // #error: must be a constant value
uptr[<2>] ok16 = (uptr[<2>])(int*[<2>]){ &g, &arr[1] };
Tag ok15 = { .addr = 5, .tag = 1 };

fn int main()
{
	return 0;
}
