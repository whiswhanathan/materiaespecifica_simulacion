import matplotlib.pyplot as plt
import numpy as np


directorio = '/home/cluster/alum-fisica/marcos.sansores/especifica/graficas/'

archivo = directorio + 'archivo_salida.dat'

print('nombre del archivo:',archivo)
data = np.loadtxt(archivo)

x = data[:,0]
y = data[:,2]
y_2 = data[:,3]
y_delta = data[:,6]
fig, ax = plt.subplots()

ax.plot(x,y, color='tab:grey', label='J0 formula')
ax.plot(x,y_2, color='tab:blue', label='J0 fortran')
ax.plot(x,y_delta, color='tab:red', label='J0 Delta')
plt.title("Gráfica")
plt.xlabel("$x$")
plt.ylabel("$J0(x)$")
plt.legend()
plt.show()

