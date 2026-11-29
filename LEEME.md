# FIN443 · Evaluación 2

## Pregunta

¿El aumento de las correlaciones bursátiles en las crisis latinoamericanas de 2005 a 2025 refleja contagio financiero o interdependencia, y qué parte del comovimiento en dólares se asocia con el tipo de cambio?

## Datos

La entrada por defecto es `datos/base_unidas.csv`. Contiene cotizaciones y retornos de Argentina, Brasil, Chile, México y Perú en moneda local y USD, los tipos de cambio y los controles S&P 500 y VIX. La muestra del análisis comprende 4.564 sesiones entre el 5 de enero de 2005 y el 30 de diciembre de 2025. El origen y las transformaciones de las series se describen en la sección 2 de `informe.pdf`. Se incluye también el Excel de origen.

La huella MD5 del Excel citada en el informe es `d1509f43d08346281d482607f0c8e419`. La ejecución con el CSV equivalente registra `d56848c68975d185cb6497f54cf31942`, que corresponde al archivo que efectivamente lee el comando.

**Fuentes:** Investing.com (S&P Merval y tipos de cambio USD/CLP, BRL, MXN, ARS y PEN), findic.cl (IPSA), Banco Central de Reserva del Perú (S&P/BVL, variación diaria reconstruida como índice base 100) y archivos descargados por el grupo (Ibovespa, IPC, S&P 500 y VIX). Los archivos originales están en `datos/originales/`. Colombia se excluye porque el COLCAP existe recién desde 2008. En Argentina se usa el tipo de cambio oficial.

## Ejecución

Desde la raíz del repositorio, ejecuta esta línea:

```sh
Rscript codigo/main.R
```

La corrida se comprobó con **R 4.3.3** utilizando los paquetes incluidos en R. El uso de `readxl` se limita a la lectura opcional de un Excel. En RStudio, abre `codigo/main.R` y pulsa **Source**. La configuración se encuentra en `codigo/parametros.R` y usa **999 réplicas de bootstrap** con semilla **443**.

## Salidas y verificación

El comando genera en `resultados/` las tablas CSV, los gráficos PNG, la bitácora de ejecución y `numeros_informe.csv`, que identifica las cifras y sus bloques de código. El análisis abarca correlaciones, pruebas de contagio, descomposición cambiaria, colas, spillovers y carteras. El PDF se entrega por separado.

Para ejecutar las pruebas de validación, usa `Rscript codigo/verificacion.R`. Para reproducir durante la defensa los diez pares del episodio de Lehman con la ventana de crisis de 30 sesiones, usa `Rscript codigo/defensa.R Lehman 30`.
