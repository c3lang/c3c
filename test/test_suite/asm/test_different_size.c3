// #opt: --use-stdlib=no
// #target: macos-x64
import std;
fn int main()
{
    asm
    {
        movl $eax, [$ax+$ecx]; // #error: '$ax' has the wrong size to be used in an address
    }
    return 0;
}