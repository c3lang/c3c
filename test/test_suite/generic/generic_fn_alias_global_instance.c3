// #opt: --use-stdlib=no
// #opt: --no-entry
module gen <Type>;
alias Cb = fn void(Type);
struct Holder { Cb cb; int x; }

module test;
import gen;
Holder{int} g;
fn void main() { g.x = 1; }
