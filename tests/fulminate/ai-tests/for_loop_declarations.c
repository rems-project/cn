/* Variables declared in the header of a for loop are registered when they are
   initialised and released after the loop, however the loop is left. */
int sum_below(int n)
{
  int t = 0;
  for (int i = 0; i < n; i++) {
    t += i;
  }
  return t;
}

int two_declarators(int n)
{
  int t = 0;
  for (int i = 0, j = n; i < j; i++, j--) {
    t += j - i;
  }
  return t;
}

int nested(int n)
{
  int t = 0;
  for (int i = 0; i < n; i++) {
    for (int j = 0; j < i; j++) {
      t += 1;
    }
  }
  return t;
}

int unbraced_body(int n)
{
  int t = 0;
  for (int i = 0; i < n; i++)
    t += 2;
  return t;
}

int left_early(int n)
{
  int t = 0;
  for (int i = 0; i < n; i++) {
    if (i == 1)
      continue;
    if (i == 3)
      break;
    t += i;
  }
  for (int k = 0; k < n; k++) {
    if (k == 2)
      return t + k;
  }
  return -1;
}

int under_if(int n)
{
  int t = 0;
  if (n > 0)
    for (int i = 0; i < n; i++) {
      t += 1;
    }
  return t;
}

int main(void)
{
  return sum_below(4) - 6 + two_declarators(4) - 6 + nested(4) - 6 + unbraced_body(3) - 6
         + left_early(5) - 4 + under_if(3) - 3;
}
