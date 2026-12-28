// #opt: --use-stdlib=no
module test;
$featdef A;
$featdef B;
$featdef UNKNOWN = A | NOPE; // #error: 'NOPE' is not a defined feature
$featdef CONST = A | true; // #error: may only refer to other features
$featdef PLUS = A + B; // #error: Only feature names
$featdef LOGIC = A && B; // #error: Only feature names
$featdef LOWER = A | b; // #error: Only feature names
$featdef PATH = test::A; // #error: Only feature names
$featdef SELF = !SELF; // #error: The default of feature 'SELF' depends on itself
$featdef CYC1 = A & CYC2; // #error: The default of feature 'CYC1' depends on itself
$featdef CYC2 = B | CYC1;
