import numpy as np
import matplotlib.pyplot as plt

pot = np.loadtxt("double_well_potential.dat")

plt.plot(pot[:,0], pot[:,1])

plt.xlabel("x")
plt.ylabel("V(x)")
plt.title("Double Well Potential")

plt.grid()
plt.show()
