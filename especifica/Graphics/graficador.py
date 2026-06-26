import matplotlib.pyplot as plt
import numpy as np


directorio = '/home/cluster/alum-fisica/marcos.sansores/especifica/graficas/'

archivo = directorio + 'archivo_salida.dat'

print('nombre del archivo:',archivo)
data = np.loadtxt(archivo)

x = data[:,0]
y = data[:,1]

fig, ax = plt.subplots()

ax.plot(x,y, color='tab:grey')
plt.title("Gráfica")
plt.xlabel("$x$")
plt.ylabel("$\cos(x)")
plt.show()

