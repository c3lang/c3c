// #opt: --use-stdlib=no
alias x @private = y; // #error: A local symbol like
int y @local = 1;
