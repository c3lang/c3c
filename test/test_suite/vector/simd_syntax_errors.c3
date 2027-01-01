// #opt: --use-stdlib=no
alias TypeA1 = int[<4:>]; // #error: Expected 'simd' here
alias TypeA2 = int[<4:foo>]; // #error: Expected 'simd' here
alias TypeA3 = int[<4:SIMD>]; // #error: Expected 'simd' here
alias TypeA4 = int[<4:Simd>]; // #error: Expected 'simd' here
alias TypeA5 = int[<4:@simd>]; // #error: Expected 'simd' here
alias TypeA6 = int[<4:$simd>]; // #error: Expected 'simd' here
alias TypeA7 = int[<4:"simd">]; // #error: Expected 'simd' here
alias TypeA8 = int[<4:4>]; // #error: Expected 'simd' here
alias TypeA9 = int[<simd:4>]; // #error: Expected 'simd' here
alias TypeB1 = int[<4 simd>]; // #error: Expected '>]'
alias TypeB2 = int[<4 @simd>]; // #error: Expected '>]'
alias TypeB3 = int[<4, simd>]; // #error: Expected '>]'
alias TypeB4 = int[<4::simd>]; // #error: Expected '>]'
alias TypeB5 = int[<4:simd:simd>]; // #error: Expected '>]'
alias TypeB6 = int[<4:simd foo>]; // #error: Expected '>]'
alias TypeB7 = int[<4:simd]; // #error: Expected '>]'
alias TypeB8 = int[<*:simd>]; // #error: Expected '>]'
alias TypeB9 = int[<:simd>]; // #error: An expression was expected
alias TypeC1 = int[4:simd]; // #error: Expected ']'
typedef TypeC2 = int[<4:foo>]; // #error: Expected 'simd' here
struct Foo { int[<4:foo>] a; } // #error: Expected 'simd' here
fn void param(int[<4:foo>] x) {} // #error: Expected 'simd' here
fn int[<4:foo>] ret() => {}; // #error: Expected 'simd' here
fn void local()
{
	int[<4:foo>] x; // #error: Expected 'simd' here
}
