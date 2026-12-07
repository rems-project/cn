// Accesses whose address lies inside a compound literal are not instrumented: the
// literal is an unnamed object (C11 6.5.2.5) that Fulminate does not register in the
// ghost state, so an ownership check on it would always fail.  Accesses whose address
// is in a named object are still checked, even where a literal appears as the index
// or the value.  Before the fix, the member reads below failed with "Load failed".

struct in { int x, y; };
struct out { struct in in; int z; };

int main(void)
/*@ ensures return == 0; @*/
{
  int arr[2] = { 1, 2 };
  int i = 0;
  struct in a = { 1, 2 };
  int r1 = (struct in){ 5, 6 }.x;             // member of a literal
  int r2 = (struct out){ { 7, 8 }, 9 }.in.y;  // nested member
  int r3 = (int[]){ 3, 4 }[i];                // element of an array literal
  int r4 = i[(int[]){ 3, 4 }];                // the same, written the other way round
  int r5 = arr[(int){ 1 }];                   // a named array indexed by a literal: checked
  (int){ 3 } = 4;                             // a store into a literal
  ((struct in){ 1, 2 }).x += 1;               // a compound assignment into a literal
  arr[(int){ 0 }] = a.y;                      // a store into a named array: checked
  if (r1 != 5 || r2 != 8 || r3 != 3 || r4 != 3 || r5 != 2) return 1;
  if (arr[0] != 2 || arr[1] != 2) return 2;
  return 0;
}
