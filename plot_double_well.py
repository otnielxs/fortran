import numpy as np
import matplotlib.pyplot as plt

data = np.loadtxt("double_well.dat")

x = data[:,0]

psi0 = data[:,1]
psi1 = data[:,2]
psi2 = data[:,3]

plt.plot(x, psi0, label="Ground State")
plt.plot(x, psi1, label="1st Excited")
plt.plot(x, psi2, label="2nd Excited")

plt.xlabel("x")
plt.ylabel("Psi(x)")
plt.legend()
plt.grid()

plt.show()
