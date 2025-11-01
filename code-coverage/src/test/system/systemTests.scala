package testing

val cFile1: String =
  """#include <stdio.h>
    |
    |int my_global = 45;
    |
    |int test() { return 0; }
    |int doubler(int x)
    |{
    |    int y = x + 1;
    |    for (int i = 0; i < 10; i++)
    |    {
    |        printf("%d\n", i);
    |    }
    |    return x * 2;
    |}
    |
    |int main(int argc, char **argv)
    |{
    |    printf("Hello %d", doubler(6));
    |    return 0;
    |}""".stripMargin
val cFile2: String =
  """#include <stdio.h>
    |
    |long factorial(long n)
    |{
    |    if (n == 0)
    |    {
    |        return 1;
    |    }
    |    else
    |    {
    |        return n * factorial(n - 1);
    |    }
    |}
    |
    |int main(int argc, char **argv)
    |{
    |    if (argc <= 1)
    |    {
    |        printf("Please input a number.\n");
    |    }
    |    else
    |    {
    |        long n = 0;
    |        sscanf(argv[1], "%ld", &n);
    |
    |        printf("The factorial of %ld is %ld.\n", n, factorial(n));
    |    }
    |    return 0;
    |}""".stripMargin