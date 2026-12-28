// #opt: --use-stdlib=no
// #opt: --no-entry
module main;

excuse F;

constset Foo : fault
{
    F = F // #error: Recursive resolution of expression
}

fn void main() {}