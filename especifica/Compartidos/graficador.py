import matplotlib.pyplot as plt
import numpy as np

directorio = '/home/cluster/prof-fisica/cesar.baez/especifica_2025b/ejercicio_graficas/'

nombre_archivo = directorio + 'archivo_1.dat'
print('nombre del archivo:',nombre_archivo)

data = np.loadtxt(nombre_archivo)

x = data[:,0]
y = data[:,2]
y_2 = data[:,3]


fig, ax = plt.subplots()

ax.plot(x,y, color = 'tab:gray', label = 'J0 fórmula')
ax.plot(x,y_2, color = 'tab:red', label = 'J0 Fortran')
plt.title("Gráfica")
plt.xlabel("$x$")
plt.ylabel("$J0(x)$")
ax.legend()
plt.show()



#print(x)
