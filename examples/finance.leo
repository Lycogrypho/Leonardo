# finance.leo -- an application example: time value of money, as REPL user functions (F_0466).
#
# Load it at the terminal prompt with   :load examples/finance.leo
# Every name below is an ordinary user function, so each one also works with a symbolic
# argument: derive(pv(100, r, 5), r) is the sensitivity of a present value to the rate.
#
# Rates are per period, as decimals (0.05 is 5%); n counts periods.

# Future value of p after n periods at rate r, compounded once per period.
fv(p, r, n) := p*(1 + r)^n

# Present value of an amount f received after n periods.
pv(f, r, n) := f/(1 + r)^n

# Present value of 1 paid at the end of each of n periods (the annuity factor).
annuity(r, n) := (1 - (1 + r)^(-n))/r

# The level payment that repays a loan p over n periods at rate r.
pmt(p, r, n) := p/annuity(r, n)

# The effective rate of a nominal rate r compounded m times per period.
effective(r, m) := (1 + r/m)^m - 1

# The effective rate of a nominal rate r compounded continuously.
continuous(r) := exp(r) - 1

# Net present value of a row of cash flows c = [[c0, c1, ...]], c0 now, one period apart.
npv(r, c) := sum(at(c, 1, k)/(1 + r)^(k - 1), k, 1, at(size(c), 1, 2))

# Internal rate of return: the rate at which npv is zero, searched from 10%.
irr(c) := at(nsolve([[npv(x, c)]], [[x]], [[0.1]]), 1, 1)
