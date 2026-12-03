import numpy as np
import matplotlib.pyplot as plt

data = np.loadtxt("hydrogen_ground.dat")

r = data[:,0]
u = data[:,1]

plt.plot(r,u)

plt.xlabel("r")
plt.ylabel("u(r)")

plt.grid()
plt.show()
