// #opt: --use-stdlib=no
alias Fn = fn void(int* a @noalias, int* b); // #error: function type
