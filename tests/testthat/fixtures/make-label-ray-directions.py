# Works out the cosine and sine of each of the label placer's 36 ray angles
# to 90 digits, for test-label-auto-rays.R and the `label_ray_cos` and
# `label_ray_sin` tables of R/label_auto.R. For each angle it prints the
# correctly rounded double and the rest of the exact value, rounded, as
# hexadecimal doubles, which R reads exactly.
#
# The angles are the doubles R gives, read from standard input. Run from the
# package root:
#   Rscript -e 'a <- seq(0, 2 * pi, length.out = 37)[-37]; cat(sprintf("%a\n", a), sep = "")' |
#     python3 tests/testthat/fixtures/make-label-ray-directions.py
import sys
from decimal import Decimal, getcontext

getcontext().prec = 90


def dsin(x):
    term = x
    total = x
    n = 1
    while abs(term) > Decimal(10) ** -85:
        term = -term * x * x / ((2 * n) * (2 * n + 1))
        total += term
        n += 1
    return total


def dcos(x):
    term = Decimal(1)
    total = Decimal(1)
    n = 1
    while abs(term) > Decimal(10) ** -85:
        term = -term * x * x / ((2 * n - 1) * (2 * n))
        total += term
        n += 1
    return total


columns = {"angle": [], "cos": [], "cos_rest": [], "sin": [], "sin_rest": []}
for line in sys.stdin:
    angle = float.fromhex(line.strip())
    x = Decimal(angle)
    columns["angle"].append(angle.hex())
    for name, exact in (("cos", dcos(x)), ("sin", dsin(x))):
        # float() of a Decimal rounds correctly to the nearest double
        nearest = float(exact)
        columns[name].append(nearest.hex())
        columns[name + "_rest"].append(float(exact - Decimal(nearest)).hex())

print("ray_reference <- data.frame(")
names = list(columns)
for i, name in enumerate(names):
    end = "," if i < len(names) - 1 else ""
    print("  %s = c(%s)%s" % (name, ", ".join(columns[name]), end))
print(")")
