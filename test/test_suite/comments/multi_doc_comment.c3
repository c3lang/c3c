// #opt: --use-stdlib=no
<* @require expr != null : "null expr" *>
<* @require interp != null : "null interp" *> // #error:  Multiple doc-comment blocks are not allowed. You can try combining them into a single
fn EvalResult handle_impl(Expr* expr, Env* env, Interp* interp) {}