// #opt: --use-stdlib=no
macro @foo($Type...) // #error: Type parameters may not be vaargs, use untyped macro vaargs
{
}
