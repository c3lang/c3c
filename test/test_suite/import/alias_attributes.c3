// #opt: --use-stdlib=no
module abc;

alias test @if(true) = module abc; // #error: Module aliases cannot