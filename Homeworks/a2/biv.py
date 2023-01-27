import numpy as np
import matplotlib.pyplot as plt

def biv(x, a):
    return (a**2 + 1)/2 * (1 + x**2 + a**2) ** (-3/2)

ass = list(range(-3,4))
x = np.arange(-5, 5, 0.1)
for a in ass:
    y = [biv(ii, a) for ii in x]
    tag = f'{a}'
    plt.plot(x, y, label=r'$x_2$='+tag)

plt.xlim(-5, 5)
plt.ylim(0, 0.55)
plt.legend()
plt.savefig('bivariate.pdf')
