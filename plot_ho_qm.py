import numpy as np
import matplotlib.pyplot as plt

data = np.loadtxt("ho_wavefunctions.dat", comments="#")

x = data[:,0]
psi0 = data[:,1]
psi1 = data[:,2]
psi2 = data[:,3]

plt.plot(x, psi0, label="n=0")
plt.plot(x, psi1, label="n=1")
plt.plot(x, psi2, label="n=2")

plt.xlabel("x")
plt.ylabel("psi(x)")
plt.legend()
plt.grid()
plt.show()
