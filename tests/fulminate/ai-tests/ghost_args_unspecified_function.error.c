/* Ghost arguments passed to a function without a specification. */
int bar(int p)
{
  return p;
}

int main(void)
{
  int y = bar(6 /*@ 2, 4 @*/);
  return y - 6;
}
