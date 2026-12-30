// #opt: --use-stdlib=no
module abc;

alias test = module abg; // #error: No module named
