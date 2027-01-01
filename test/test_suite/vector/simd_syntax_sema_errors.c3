// #opt: --use-stdlib=no
alias NotPowerOfTwo = int[<3:simd>]; // #error: must be a power of two
alias MissingLength = int[<simd>]; // #error: 'simd' could not be found
