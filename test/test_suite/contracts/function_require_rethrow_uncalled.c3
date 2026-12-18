int? h;

<* @require h! > 0 *> // #error: Rethrows using '!' is not allowed in contracts
fn int? rethrow(int x) => x;

fn void main()
{
}
