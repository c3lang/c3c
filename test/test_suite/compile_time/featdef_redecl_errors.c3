// #opt: --use-stdlib=no
module test;
$featdef MACOS; // #error: is a built-in feature and cannot be redeclared
$featdef A;
$featdef A = WIN32; // #error: derived $featdefs may only be declared once
$featdef B = WIN32;
$featdef B = WIN32; // #error: derived $featdefs may only be declared once
