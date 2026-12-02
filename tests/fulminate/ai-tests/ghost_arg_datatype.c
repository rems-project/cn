/* A ghost argument of a datatype: its type gets a tag in the ghost argument enum. */
/*@ datatype d { D1 {}, D2 { integer x } } @*/

int g(int v)
/*@ requires cn_ghost datatype d k; true; ensures return == v; @*/
{
  return v;
}

int main(void)
{
  return g(0 /*@ D1 {} @*/);
}
