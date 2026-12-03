import numpy as np
import matplotlib.pyplot as plt

pot = np.loadtxt("coloumb_like_potential.dat")

plt.plot(pot[:,0], pot[:,1])

plt.xlabel("x")
plt.ylabel("V(x)")
plt.title("Coloumb like Potential")

plt.grid()
plt.show()
