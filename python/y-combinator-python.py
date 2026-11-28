print("Hello world")
logic = (lambda recur: lambda n: 0 if n == 0 else (n + recur(n - 1)))
sum_n = lambda step: lambda next: step(lambda n: next(next)(n))

y_combinator = lambda step: (lambda next: step(lambda n: next(next)(n)))(lambda next: step(lambda n: next(next)(n)))
print(sum_n(logic)(sum_n(logic))(10))
print(y_combinator(lambda recur: lambda n: 0 if n == 0 else (n + recur(n - 1)))(10))

