// A GNU statement expression's block-scope locals are released from the ghost
// state after its last statement, not inside it: the last statement is also
// where Fulminate captures the expression's value (`T __cn_gcc_N = ...;`) and
// wraps the read (`CN_LOAD(v)`), so a release placed one character before its
// end splits both.  Each function below returns through such an expression.

int last_is_variable(void)
/*@ ensures return == 3; @*/
{
  int r = ({ int v; v = 3; v; });
  return r;
}

int last_is_expression(void)
/*@ ensures return == 7; @*/
{
  return ({ int a = 3, b = 4; a + b; });
}

int nested(void)
/*@ ensures return == 10; @*/
{
  int s = 0;
  {
    int x = ({ int inner = 10; inner; });
    s = x;
  }
  return s;
}

int main(void)
/*@ ensures return == 0; @*/
{
  if (last_is_variable() != 3) return 1;
  if (last_is_expression() != 7) return 2;
  if (nested() != 10) return 3;
  return 0;
}
