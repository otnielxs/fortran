import numpy as np
import matplotlib.pyplot as plt

data = np.loadtxt("finite_well.dat")
pot = np.loadtxt("potential.dat")

x = data[:,0]

psi1 = data[:,1]
psi2 = data[:,2]
psi3 = data[:,3]

V = pot[:,1]

plt.plot(x, psi1, label="psi1")
plt.plot(x, psi2, label="psi2")
plt.plot(x, psi3, label="psi3")

plt.plot(x, V/15.0, "k--", label="V(x) scaled")

plt.legend()
plt.grid()
plt.show()
