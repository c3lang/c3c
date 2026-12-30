// #opt: --use-stdlib=no
const FOO = 3;
int BAR = 4; // #error: This looks like a constant variable, did you forget 'const'?

const BAZ = "ofke";

FOOBAR; // #error: Expected the start of a global declaration here