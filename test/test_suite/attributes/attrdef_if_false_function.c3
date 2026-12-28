// #opt: --use-stdlib=no
attrmacro @Never = @if(false); // #error: '@if' cannot be used here
attrmacro @Feat = @feat(FOO); // #error: '@feat' cannot be used here
