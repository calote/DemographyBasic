# Funciones auxiliares para cálculo de tablas de vida

Estas funciones calculan diferentes columnas de una tabla de vida a
partir de las tasas de mortalidad centralizadas.

## Usage

``` r
f_tb_qx(Mx, ultima_abierta = TRUE)

f_tb_px(qx)

f_tb_lx(px, l0 = 1e+05)

f_tb_dx(lx, qx)

f_tb_Lx(lx, dx, Mx, ultima_abierta = TRUE)

f_tb_Tx(Lx)

f_tb_ex(Tx, lx)

f_tb_Sx(Lx, lx)
```

## Arguments

- Mx:

  Vector de tasas de mortalidad (para f_tb_Lx).

- ultima_abierta:

  Lógico (para \`f_tb_qx()\` y \`f_tb_Lx()\`). Si TRUE (por defecto,
  comportamiento clásico), la última edad se trata como intervalo
  abierto: \`q_ult = 1\` y \`L_ult = l_ult / Mx_ult\`. Si FALSE, \`q_ult
  = 2\*Mx_ult/(2+Mx_ult)\` y \`L_ult = l_ult - 0.5\*dx_ult\`, lo que
  permite trabajar con tramos no cerrados o series de edades simples.

- qx:

  Vector de probabilidades de muerte (para f_tb_dx).

- px:

  Vector de probabilidades de supervivencia.

- l0:

  Población inicial o radix (para f_tb_lx). Por defecto 100000.

- lx:

  Vector de supervivientes (para f_tb_ex, f_tb_Sx).

- dx:

  Vector de defunciones en el intervalo.

- Lx:

  Vector de personas-año vividas (para f_tb_Tx, f_tb_ex, f_tb_Sx).

- Tx:

  Vector acumulado de persona-años (para f_tb_ex).
