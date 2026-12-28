// #opt: --use-stdlib=no
module test;
$featdef B = @feat(WIN32);
$featdef B; // #error: 'B' was already declared, and derived $featdefs may only be declared once.
