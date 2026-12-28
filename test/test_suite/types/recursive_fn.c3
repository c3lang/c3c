// #opt: --use-stdlib=no
alias BlahFn = fn int(BlahFn f); // #error: Recursive definition of 'BlahFn'