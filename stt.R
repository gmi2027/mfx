# ============================================================
#  MIS FUNCIONES DE ESTADÍSTICA, EN ESPAÑOL
#  Solo usa R básico: no hay que instalar librerías.
#
#  Para cargarlas:   source("stt.R", encoding = "UTF-8")
#  Menú paso a paso:  inicio()
#  Lista de funciones: ayuda()
#  Para practicar:    base <- base_ejemplo()
#
#  Cada función muestra el resultado, lo interpreta y al final
#  dice cuál es el código de R que hace lo mismo.
# ============================================================

# ---------- Herramientas internas ----------

.num <- function(x, d = 2) {
  formatC(x, format = "f", digits = d, decimal.mark = ",", big.mark = ".")
}
.p <- function(p) if (p < 0.001) "menor a 0,001" else paste("=", .num(p, 3))
.pct <- function(x, d = 1) paste0(.num(100 * x, d), "%")
# Si falta un paquete, lo instala solo
.instalado <- function(p) requireNamespace(p, quietly = TRUE)
.necesita <- function(p, si_falla) {
  if (.instalado(p)) return(invisible(TRUE))
  cat("\nFalta el paquete ", p, ". Lo instalo ahora; puede tardar un par de minutos...\n", sep = "")
  op <- options(install.packages.compile.from.source = "never"); on.exit(options(op))
  r <- getOption("repos")
  if (length(r) == 0 || is.na(r["CRAN"]) || r["CRAN"] %in% c("@CRAN@", "")) r <- c(CRAN = "https://cloud.r-project.org")
  lib <- .libPaths()[1]
  if (file.access(lib, 2) != 0) {   # sin permiso en la carpeta de R: usa la carpeta personal
    lib <- strsplit(Sys.getenv("R_LIBS_USER"), .Platform$path.sep)[[1]][1]
    if (is.na(lib) || lib %in% c("", "NULL")) lib <- file.path(path.expand("~"), "R_paquetes")
    dir.create(lib, recursive = TRUE, showWarnings = FALSE)
    .libPaths(c(lib, .libPaths()))
  }
  try(suppressWarnings(utils::install.packages(p, lib = lib, repos = r, quiet = TRUE)), silent = TRUE)
  if (!.instalado(p)) stop("No pude instalar ", p, ". Puede que no haya internet o que este computador no permita instalar. ",
                           si_falla, call. = FALSE)
  cat("Listo, ", p, " quedó instalado.\n", sep = "")
  invisible(TRUE)
}
.titulo <- function(t) cat("\n==", t, "==\n")
.linea <- function(...) cat(strwrap(paste0(...), width = 78, exdent = 2), sep = "\n")
.codigo <- function(...) cat("\nEn R se escribe:  ", ..., "\n\n", sep = "")

.frase_p <- function(p, nula, cola = "dos") {
  veces <- if (p < 0.001) "menos del 0,1% de las veces"
           else paste0("cerca del ", .pct(p), " de las veces")
  .linea("- Valor p ", .p(p), ": si ", nula, ", datos como estos o más extremos",
         if (cola != "dos") " hacia ese lado" else "", " saldrían ", veces, ".")
  if (p < 0.05) .linea("- Decisión: rechazas la hipótesis nula. Es estadísticamente significativo (corte de 0,05).")
  else .linea("- Decisión: no rechazas la hipótesis nula. No es estadísticamente significativo (corte de 0,05). ",
              "Eso no demuestra que la nula sea cierta: mira el intervalo y la muestra.")
}

# cola: "dos" (distinto), "izquierda" (menor) o "derecha" (mayor)
.alt <- function(cola) {
  if (!cola %in% c("dos", "izquierda", "derecha"))
    stop("cola debe ser \"dos\", \"izquierda\" o \"derecha\".", call. = FALSE)
  c(dos = "two.sided", izquierda = "less", derecha = "greater")[[cola]]
}
.alt_cod <- function(cola) if (cola == "dos") "" else paste0(", alternative = \"", .alt(cola), "\"")

.hipotesis <- function(nula, alternativa, cola = NULL) {
  cat("\nHipótesis:\n")
  .linea("- Nula (H0): ", nula, ".")
  .linea("- Alternativa (H1): ", alternativa, ".")
  if (!is.null(cola)) .linea("- Prueba de ", c(dos = "dos colas", izquierda = "una cola, a la izquierda",
                                              derecha = "una cola, a la derecha")[[cola]], ".")
}

.ic <- function(ci, cola, f) switch(cola, dos = paste(f(ci[1]), "a", f(ci[2])),
                                    izquierda = paste("como máximo", f(ci[2])), derecha = paste("como mínimo", f(ci[1])))

.aviso_cola <- function(cola, dif) {
  if (cola == "dos") return(invisible())
  if ((cola == "izquierda" && dif > 0) || (cola == "derecha" && dif < 0))
    .linea("- Ojo: el resultado salió hacia el lado contrario de tu hipótesis.")
  .linea("- Una sola cola vale solo si la elegiste antes de ver los datos. Si no, usa dos colas.")
}

.tamano <- function(v, cortes, nombres = c("muy pequeño", "pequeño", "mediano", "grande")) {
  nombres[findInterval(abs(v), cortes) + 1]
}

.numerica <- function(x, nombre = "La variable") {
  if (!is.numeric(x))
    stop(nombre, " no es numérica. Revisa con class(). ",
         "Si son números guardados como texto, usa as.numeric().", call. = FALSE)
  x
}

.sin_na <- function(x) {
  n <- sum(is.na(x))
  if (n > 0) cat("Aviso: se dejaron fuera", n, "datos perdidos.\n")
  x <- x[!is.na(x)]
  if (length(x) == 0) stop("No quedan datos válidos.", call. = FALSE)
  x
}

.datos_formula <- function(formula, base) {
  if (!inherits(formula, "formula"))
    stop("Escríbelo así: resultado ~ grupo, base", call. = FALSE)
  faltan <- setdiff(all.vars(formula), c(names(base), "."))
  if (length(faltan) > 0)
    stop("No encuentro en la base: ", paste(faltan, collapse = ", "), call. = FALSE)
  d <- model.frame(formula, base, na.action = na.omit)
  fuera <- nrow(base) - nrow(d)
  if (fuera > 0) cat("Aviso: se dejaron fuera", fuera, "casos con datos perdidos.\n")
  d
}

# ---------- 1. Mirar la base ----------

revisar <- function(base) {
  .titulo("REVISIÓN DE LA BASE")
  cat("Filas:", nrow(base), "  Columnas:", ncol(base),
      "  Filas repetidas:", sum(duplicated(base)), "\n\n")
  print(data.frame(
    variable = .con_descripcion(base, names(base)),
    tipo = vapply(base, function(x) class(x)[1], ""),
    perdidos = vapply(base, function(x) sum(is.na(x)), 0L),
    valores_distintos = vapply(base, function(x) length(unique(x[!is.na(x)])), 0L),
    row.names = NULL))
  .codigo("str(base); summary(base); colSums(is.na(base))")
  invisible(base)
}

# Abre la base como planilla. En RStudio aparece en una pestaña, arriba de la consola.
ver_base <- function(base) {
  abierta <- interactive() && tryCatch({ View(base, "Base de datos"); TRUE }, error = function(e) FALSE)
  if (abierta) {
    cat("\nLa base se abrió como planilla: ", nrow(base), " filas y ", ncol(base), " columnas.\n", sep = "")
    cat("Búscala en las pestañas de arriba de la consola. Es solo para mirar: no cambia los datos.\n")
  } else {
    cat("\nNo pude abrir la planilla aparte. Estas son las primeras 20 filas:\n\n")
    print(utils::head(as.data.frame(base), 20))
  }
  .codigo("View(base)")
  invisible(base)
}

# ---------- 2. Descriptivos ----------

media <- function(x) {
  x <- .sin_na(.numerica(x)); m <- mean(x)
  .linea("Media = ", .num(m), ". Es el promedio de ", length(x), " casos.")
  if (length(x) > 2 && sd(x) > 0 && abs(m - median(x)) > 0.3 * sd(x))
    .linea("Ojo: está lejos de la mediana (", .num(median(x)),
           "). Puede haber casos extremos; reporta las dos.")
  .codigo("mean(x, na.rm = TRUE)")
  invisible(m)
}

mediana <- function(x) {
  x <- .sin_na(.numerica(x)); m <- median(x)
  .linea("Mediana = ", .num(m), ". La mitad de los casos está en ese valor o por debajo, ",
         "y la otra mitad en ese valor o por encima.")
  .codigo("median(x, na.rm = TRUE)")
  invisible(m)
}

moda <- function(x) {
  x <- .sin_na(x); t <- table(x); m <- names(t)[t == max(t)]
  if (max(t) == 1) .linea("No hay moda: ningún valor se repite.")
  else .linea("Moda = ", paste(m, collapse = " y "), ". Es el valor más frecuente: aparece ",
              max(t), " veces", if (length(m) > 1) " cada uno" else "",
              " (", .pct(max(t) / length(x)), " de los casos).")
  .codigo("sort(table(x), decreasing = TRUE)")
  invisible(m)
}

descriptivos <- function(x) {
  x <- .sin_na(.numerica(x)); n <- length(x)
  if (n < 2) stop("Se necesitan al menos 2 datos.", call. = FALSE)
  s <- sd(x); ee <- s / sqrt(n); t <- qt(0.975, n - 1); q <- quantile(x, c(.25, .75))
  .titulo("DESCRIPTIVOS")
  cat("Casos:              ", n, "\nMedia:              ", .num(mean(x)),
      "\nMediana:            ", .num(median(x)), "\nVarianza (s²):      ", .num(s^2),
      "\nDesviación (s):     ", .num(s), "\nError estándar (EE):", .num(ee),
      "\nMínimo y máximo:    ", .num(min(x)), "a", .num(max(x)),
      "\nCuartiles 1 y 3:    ", .num(q[1]), "a", .num(q[2]), "\n\nQué dice:\n")
  .linea("- Las personas se alejan unos ", .num(s), " puntos del promedio.")
  .linea("- El promedio se movería unos ", .num(ee), " puntos de muestra en muestra.")
  .linea("- Con 95% de confianza, el promedio de la población está entre ",
         .num(mean(x) - t * ee), " y ", .num(mean(x) + t * ee), ".")
  lim <- 1.5 * (q[2] - q[1]); ext <- sum(x < q[1] - lim | x > q[2] + lim)
  if (ext > 0) .linea("- Hay ", ext, " posibles casos extremos. Míralos con cajas().")
  .codigo("summary(x); sd(x); sd(x) / sqrt(length(x))")
  invisible(c(media = mean(x), de = s, ee = ee))
}

.corto <- function(x) format(x, big.mark = ".", decimal.mark = ",", trim = TRUE, scientific = FALSE)

frecuencias <- function(x) {
  .titulo("TABLA DE FRECUENCIAS")
  x <- .sin_na(x)
  tramos <- is.numeric(x) && length(unique(x)) > 10
  if (tramos) {
    k <- pretty(x, 6)
    x <- cut(x, k, include.lowest = TRUE, dig.lab = 10,
             labels = paste("más de", .corto(head(k, -1)), "a", .corto(k[-1])))
    levels(x)[1] <- paste("de", .corto(k[1]), "a", .corto(k[2]))
    cat("Hay muchos valores distintos, así que los agrupé en tramos.\n")
  }
  t <- table(x)
  print(data.frame(categoria = names(t), casos = as.vector(t),
                   porcentaje = .pct(as.vector(prop.table(t)))), row.names = FALSE)
  .codigo(if (tramos) "table(cut(x, pretty(x, 6), include.lowest = TRUE))"
          else "table(x); prop.table(table(x))")
  invisible(t)
}

# ---------- 3. Comparar medias ----------

# Dos grupos distintos:  comparar_medias(estres ~ grupo, base)
comparar_medias <- function(formula, base, cola = "dos") {
  d <- .datos_formula(formula, base)
  y <- .numerica(d[[1]], "El resultado"); g <- droplevels(factor(d[[2]]))
  if (nlevels(g) < 2) stop("Solo un grupo tiene datos en esa variable, así que no hay con quién comparar.", call. = FALSE)
  if (nlevels(g) != 2)
    stop("Hay ", nlevels(g), " grupos. Con 3 o más usa comparar_varios().", call. = FALSE)
  n <- tapply(y, g, length); m <- tapply(y, g, mean); s <- tapply(y, g, sd)
  if (min(n) < 2) stop("Cada grupo necesita al menos 2 casos.", call. = FALSE)
  r <- t.test(y ~ g, alternative = .alt(cola))
  dif <- unname(m[1] - m[2])
  de <- sqrt(((n[1] - 1) * s[1]^2 + (n[2] - 1) * s[2]^2) / (sum(n) - 2))
  dc <- unname(dif / de); L <- levels(g)
  .titulo("COMPARACIÓN DE DOS MEDIAS (t de Student, versión de Welch)")
  que <- paste("el promedio de", names(d)[1])
  .hipotesis(switch(cola, dos = paste(que, "es igual en", L[1], "y en", L[2]),
                    izquierda = paste(que, "es igual o mayor en", L[1], "que en", L[2]),
                    derecha = paste(que, "es igual o menor en", L[1], "que en", L[2])),
             switch(cola, dos = paste(que, "es distinto entre", L[1], "y", L[2]),
                    izquierda = paste(que, "es menor en", L[1], "que en", L[2]),
                    derecha = paste(que, "es mayor en", L[1], "que en", L[2])), cola)
  cat("\n")
  print(data.frame(grupo = L, casos = as.vector(n), media = .num(as.vector(m)),
                   desviacion = .num(as.vector(s))), row.names = FALSE)
  cat("\nt(", .num(r$parameter, 1), ") = ", .num(r$statistic), "   p ", .p(r$p.value),
      "   d = ", .num(dc), "\nDiferencia (", L[1], " menos ", L[2], ") = ", .num(dif), "   IC 95%: ",
      .ic(r$conf.int, cola, .num), "\n\nQué dice:\n", sep = "")
  .linea("- ", L[if (dif >= 0) 1 else 2], " tiene un promedio ", .num(abs(dif)),
         " puntos más alto que ", L[if (dif >= 0) 2 else 1], ".")
  .frase_p(r$p.value, "no hubiera diferencia en la población", cola)
  .linea("- El intervalo ", if (r$conf.int[1] <= 0 && r$conf.int[2] >= 0) "cruza el cero: los datos calzan también con que no haya diferencia."
         else "no cruza el cero.")
  .linea("- Tamaño del efecto: ", .tamano(dc, c(.2, .5, .8)), " (d = ", .num(dc), ").")
  .aviso_cola(cola, dif)
  .linea("- Solo puedes hablar de causa si los grupos se asignaron al azar.")
  if (min(n) < 30) .linea("- Ojo: hay un grupo con menos de 30 casos. Mira la forma de los datos con histograma().")
  .codigo("t.test(", deparse(formula), ", data = base", .alt_cod(cola), ")")
  invisible(r)
}

# Las mismas personas:  comparar_antes_despues(base$antes, base$despues)
comparar_antes_despues <- function(antes, despues, cola = "dos") {
  if (length(antes) != length(despues))
    stop("'antes' y 'despues' deben tener el mismo largo: una fila por persona.", call. = FALSE)
  .numerica(antes, "'antes'"); .numerica(despues, "'despues'")
  ok <- complete.cases(antes, despues)
  if (any(!ok)) cat("Aviso: se dejaron fuera", sum(!ok), "personas sin las dos mediciones.\n")
  a <- antes[ok]; b <- despues[ok]; r <- t.test(b, a, paired = TRUE, alternative = .alt(cola))
  dif <- mean(b - a); dz <- dif / sd(b - a)
  .titulo("ANTES Y DESPUÉS (t pareada, mismas personas)")
  .hipotesis(switch(cola, dos = "el promedio no cambió", izquierda = "el promedio se mantuvo o subió",
                    derecha = "el promedio se mantuvo o bajó"),
             switch(cola, dos = "el promedio cambió", izquierda = "el promedio bajó", derecha = "el promedio subió"), cola)
  cat("\n")
  cat("Personas: ", length(a), "   Antes: ", .num(mean(a)), "   Después: ", .num(mean(b)),
      "\nCambio = ", .num(dif), "   IC 95%: ", .ic(r$conf.int, cola, .num),
      "\nt(", r$parameter, ") = ", .num(r$statistic), "   p ", .p(r$p.value),
      "   d del cambio = ", .num(dz), "\n\nQué dice:\n", sep = "")
  .linea("- En promedio, el puntaje ", if (dif > 0) "subió " else "bajó ", .num(abs(dif)), " puntos.")
  .frase_p(r$p.value, "no hubiera cambio en la población", cola)
  .linea("- Tamaño del cambio: ", .tamano(dz, c(.2, .5, .8)), ".")
  .aviso_cola(cola, dif)
  .linea("- Sin un grupo de comparación, no puedes atribuir el cambio al programa.")
  .codigo("t.test(despues, antes, paired = TRUE", .alt_cod(cola), ")")
  invisible(r)
}

# Tres o más grupos:  comparar_varios(estres ~ region, base)
comparar_varios <- function(formula, base) {
  d <- .datos_formula(formula, base)
  y <- .numerica(d[[1]], "El resultado"); g <- droplevels(factor(d[[2]]))
  if (nlevels(g) < 3) stop("Hay menos de 3 grupos. Usa comparar_medias().", call. = FALSE)
  m <- aov(y ~ g); a <- summary(m)[[1]]; p <- a[1, "Pr(>F)"]
  eta <- a[1, "Sum Sq"] / sum(a[, "Sum Sq"])
  s <- tapply(y, g, sd); n <- tapply(y, g, length)
  if (min(n) < 2) stop("Cada grupo necesita al menos 2 casos.", call. = FALSE)
  .titulo("COMPARACIÓN DE VARIOS GRUPOS (ANOVA)")
  .hipotesis(paste("el promedio de", names(d)[1], "es igual en todos los grupos"), "al menos un grupo es distinto")
  cat("\n")
  print(data.frame(grupo = levels(g), casos = as.vector(n),
                   media = .num(as.vector(tapply(y, g, mean))),
                   desviacion = .num(as.vector(s))), row.names = FALSE)
  cat("\nF(", a[1, "Df"], ", ", a[2, "Df"], ") = ", .num(a[1, "F value"]), "   p ", .p(p),
      "   eta² = ", .num(eta, 3), "\n\nQué dice:\n", sep = "")
  .frase_p(p, "todos los grupos tuvieran la misma media en la población")
  .linea("- El grupo explica un ", .pct(eta), " de la variación (efecto ",
         .tamano(eta, c(.01, .06, .14)), ").")
  if (p < 0.05) {
    .linea("- El ANOVA dice que al menos un grupo es distinto, pero no cuál. Eso lo dice Tukey:")
    tk <- TukeyHSD(m)$g; cat("\n")
    print(data.frame(comparacion = rownames(tk), diferencia = .num(tk[, 1]),
                     IC95 = paste(.num(tk[, 2]), "a", .num(tk[, 3])),
                     p_ajustado = ifelse(tk[, 4] < .001, "<0,001", .num(tk[, 4], 3)),
                     distintos = ifelse(tk[, 4] < .05, "sí", "no")), row.names = FALSE)
  }
  if (max(s) > 2 * min(s)) {
    w <- oneway.test(y ~ g)
    .linea("- Ojo: las desviaciones son muy distintas entre grupos. Con el ANOVA de Welch, p ",
           .p(w$p.value), ".")
  }
  .codigo("m <- aov(", deparse(formula), ", data = base); summary(m); TukeyHSD(m)")
  invisible(m)
}

# ---------- 4. Categorías y porcentajes ----------

# chi_cuadrado(base$sexo, base$termino)   Filas primero, columnas después.
chi_cuadrado <- function(filas, columnas) {
  if (length(filas) != length(columnas)) stop("Las dos variables deben tener el mismo largo.", call. = FALSE)
  ok <- complete.cases(filas, columnas)
  if (any(!ok)) cat("Aviso: se dejaron fuera", sum(!ok), "casos con datos perdidos.\n")
  orden <- function(x) droplevels(if (is.factor(x)) x else factor(as.character(x)))
  t <- table(orden(filas[ok]), orden(columnas[ok]))
  if (min(dim(t)) < 2) stop("Cada variable necesita al menos 2 categorías.", call. = FALSE)
  r <- suppressWarnings(chisq.test(t, correct = FALSE))
  k <- min(dim(t)) - 1; v <- sqrt(unname(r$statistic) / (sum(t) * k))
  .titulo("CHI CUADRADO (relación entre dos categorías)")
  .hipotesis("las dos variables no están relacionadas", "las dos variables están relacionadas")
  cat("\nCasos:\n"); print(unclass(t))
  cat("\nPorcentaje por fila:\n")
  pf <- prop.table(t, 1); print(noquote(array(.pct(pf), dim(pf), dimnames(pf))))
  cat("\nX²(", r$parameter, ") = ", .num(r$statistic), "   p ", .p(r$p.value),
      "   V de Cramér = ", .num(v), "\n\nQué dice:\n", sep = "")
  .frase_p(r$p.value, "no hubiera relación entre las dos variables")
  .linea("- Tamaño del efecto: ", .tamano(v * sqrt(k), c(.1, .3, .5)), ".")
  .linea("- Para describirla, compara los porcentajes por fila. Relación no es causa.")
  if (mean(r$expected < 5) > 0.2 || any(r$expected < 1)) {
    f <- if (all(dim(t) == 2)) fisher.test(t)$p.value
         else { set.seed(1); fisher.test(t, simulate.p.value = TRUE, B = 10000)$p.value }
    .linea("- Ojo: hay celdas con muy pocos casos esperados. Usa mejor la prueba de Fisher: p ", .p(f), ".")
  }
  .codigo("chisq.test(table(x, y), correct = FALSE)")
  invisible(r)
}

# Un porcentaje contra una meta:  proporcion(106, 290, meta = 0.36)
# Dos porcentajes entre sí:       proporcion(c(18, 31), c(168, 164))
proporcion <- function(casos, total, meta = NULL, nombres = c("Grupo 1", "Grupo 2"), cola = "dos") {
  if (length(casos) != length(total) || !length(casos) %in% 1:2)
    stop("Entrega uno o dos grupos, con sus casos y sus totales.", call. = FALSE)
  if (any(casos > total | casos < 0)) stop("Los casos no pueden superar el total.", call. = FALSE)
  if (!is.null(meta) && (meta <= 0 || meta >= 1))
    stop("Escribe la meta como proporción: 0.36, no 36.", call. = FALSE)
  pr <- casos / total; pc <- function(x) .num(100 * x, 1)
  if (length(casos) == 1) {
    if (is.null(meta)) cola <- "dos"
    r <- suppressWarnings(prop.test(casos, total, p = if (is.null(meta)) 0.5 else meta,
                                    alternative = .alt(cola), correct = FALSE))
    .titulo("UN PORCENTAJE")
    if (!is.null(meta)) {
      m <- .pct(meta)
      .hipotesis(paste("el porcentaje es", c(dos = "igual a", izquierda = "igual o mayor que", derecha = "igual o menor que")[[cola]], m),
                 paste("el porcentaje es", c(dos = "distinto de", izquierda = "menor que", derecha = "mayor que")[[cola]], m), cola)
      cat("\n")
    }
    .linea("Resultado: ", casos, " de ", total, " = ", .pct(pr), "   IC 95%: ",
           .ic(r$conf.int, cola, .pct))
    cat("\nQué dice:\n")
    .linea("- Con 95% de confianza, el porcentaje de la población ",
           if (cola == "dos") paste0("está entre ", .pct(r$conf.int[1]), " y ", .pct(r$conf.int[2]))
           else paste("es", .ic(r$conf.int, cola, .pct)), ".")
    esperado <- total * (if (is.null(meta)) pr else meta)
    if (!is.null(meta)) {
      .linea("- Comparado con la meta de ", .pct(meta), ":")
      .frase_p(r$p.value, "el porcentaje real fuera igual a la meta", cola)
      .aviso_cola(cola, pr - meta)
    }
    if (min(esperado, total - esperado) < 5) .linea("- Ojo: hay pocos casos. Usa binom.test().")
    .codigo("prop.test(", casos, ", ", total,
            if (!is.null(meta)) paste0(", p = ", meta) else "", .alt_cod(cola), ", correct = FALSE)")
  } else {
    r <- suppressWarnings(prop.test(casos, total, alternative = .alt(cola), correct = FALSE))
    .titulo("COMPARACIÓN DE DOS PORCENTAJES")
    n1 <- nombres[1]; n2 <- nombres[2]
    .hipotesis(switch(cola, dos = paste("el porcentaje es igual en", n1, "y en", n2),
                      izquierda = paste("el porcentaje es igual o mayor en", n1, "que en", n2),
                      derecha = paste("el porcentaje es igual o menor en", n1, "que en", n2)),
               switch(cola, dos = paste("el porcentaje es distinto entre", n1, "y", n2),
                      izquierda = paste("el porcentaje es menor en", n1, "que en", n2),
                      derecha = paste("el porcentaje es mayor en", n1, "que en", n2)), cola)
    cat("\n")
    cat(nombres[1], ": ", casos[1], " de ", total[1], " = ", .pct(pr[1]), "\n", nombres[2], ": ", casos[2],
        " de ", total[2], " = ", .pct(pr[2]), "\n\nQué dice:\n", sep = "")
    .linea("- Diferencia: ", .num(100 * (pr[1] - pr[2]), 1), " puntos porcentuales, ", nombres[1], " menos ", nombres[2], " (IC 95%: ",
           .ic(r$conf.int, cola, pc), ").")
    if (pr[2] > 0) .linea("- Riesgo relativo: ", .num(pr[1] / pr[2]), ". El porcentaje de ", nombres[1],
                          " es un ", .pct(pr[1] / pr[2], 0), " del de ", nombres[2], ".")
    .frase_p(r$p.value, "los dos porcentajes fueran iguales en la población", cola)
    .aviso_cola(cola, pr[1] - pr[2])
    pg <- sum(casos) / sum(total)
    if (min(total) * min(pg, 1 - pg) < 5) .linea("- Ojo: hay pocos casos. Usa fisher.test().")
    .codigo("prop.test(c(", paste(casos, collapse = ", "), "), c(", paste(total, collapse = ", "),
            ")", .alt_cod(cola), ", correct = FALSE)")
  }
  invisible(r)
}

# ---------- 5. Razones: risk ratio, odds ratio y hazard ratio ----------

# Intervalo y valor p de una razón, calculados en escala logarítmica (Wald)
.razon <- function(b, ee, cola) {
  z <- b / ee; q <- if (cola == "dos") qnorm(.975) else qnorm(.95)
  list(est = exp(b), ci = c(if (cola == "izquierda") 0 else exp(b - q * ee), if (cola == "derecha") Inf else exp(b + q * ee)),
       p = switch(cola, dos = 2 * pnorm(-abs(z)), izquierda = pnorm(z), derecha = pnorm(z, lower.tail = FALSE)))
}

.hip_razon <- function(sigla, que, n1, n2, cola) .hipotesis(
  switch(cola, dos = paste0(que, " es igual en ", n1, " y en ", n2, " (", sigla, " = 1)"),
         izquierda = paste0(que, " es igual o mayor en ", n1, " que en ", n2, " (", sigla, " de 1 o más)"),
         derecha = paste0(que, " es igual o menor en ", n1, " que en ", n2, " (", sigla, " de 1 o menos)")),
  switch(cola, dos = paste0(que, " es distinto entre ", n1, " y ", n2),
         izquierda = paste0(que, " es menor en ", n1, " que en ", n2, " (", sigla, " menor a 1)"),
         derecha = paste0(que, " es mayor en ", n1, " que en ", n2, " (", sigla, " mayor a 1)")), cola)

.cierre_razon <- function(r, cola) {
  .frase_p(r$p, "no hubiera diferencia en la población", cola)
  .linea("- El intervalo ", if (r$ci[1] <= 1 && r$ci[2] >= 1)
    "incluye el 1. En las razones, el 1 significa que no hay diferencia." else "no incluye el 1, que es el valor sin diferencia.")
  .aviso_cola(cola, log(r$est))
}

.revisar_conteos <- function(casos, total) {
  if (length(casos) != 2 || length(total) != 2 || anyNA(c(casos, total)))
    stop("Entrega dos grupos, con sus casos y sus totales.", call. = FALSE)
  if (any(casos < 0 | casos > total | total <= 0)) stop("Los casos no pueden superar el total.", call. = FALSE)
  if (any(casos == 0 | casos == total))
    stop("Hay un grupo donde el evento le pasó a todos o a nadie. Ahí la razón no se puede calcular bien: usa fisher.test().", call. = FALSE)
}

# riesgo_relativo(c(18, 31), c(168, 164), c("Programa", "Control"))   El segundo es la referencia.
riesgo_relativo <- function(casos, total, nombres = c("Grupo 1", "Grupo 2"), cola = "dos", evento = "el evento") {
  .alt(cola); .revisar_conteos(casos, total)
  pr <- casos / total; n1 <- nombres[1]; n2 <- nombres[2]
  r <- .razon(log(pr[1] / pr[2]), sqrt(1 / casos[1] - 1 / total[1] + 1 / casos[2] - 1 / total[2]), cola)
  .titulo("RISK RATIO (riesgo relativo)")
  .hip_razon("RR", "el riesgo", n1, n2, cola)
  cat("\nEvento: ", evento, "\n", n1, ": ", casos[1], " de ", total[1], " = ", .pct(pr[1]), "\n",
      n2, " (referencia): ", casos[2], " de ", total[2], " = ", .pct(pr[2]),
      "\n\nRR = ", .num(r$est), "   IC 95%: ", .ic(r$ci, cola, .num), "   p ", .p(r$p), "\n\nQué dice:\n", sep = "")
  .linea("- Riesgo relativo: el riesgo en ", n1, " es un ", .pct(r$est, 0), " del riesgo en ", n2, ".")
  .linea("- ", if (r$est < 1) "Reducción relativa" else "Aumento relativo", ": el riesgo es un ", .pct(abs(1 - r$est), 0),
         if (r$est < 1) " menor." else " mayor.")
  .linea("- Diferencia absoluta: ", .num(100 * abs(pr[1] - pr[2]), 1), " puntos porcentuales",
         if (r$est < 1) " menos." else " más.")
  .cierre_razon(r, cola)
  if (r$p < 0.05) .linea("- En la práctica: un caso ", if (r$est < 1) "menos" else "más", " por cada ",
                         ceiling(round(1 / abs(pr[1] - pr[2]), 6)), " personas (NNT), si la relación es causal.")
  .linea("- No sirve para estudios de casos y controles. Ahí se usa el odds ratio.")
  if (min(casos, total - casos) < 5) .linea("- Ojo: hay pocos casos. Confirma con fisher.test().")
  .codigo("(", casos[1], " / ", total[1], ") / (", casos[2], " / ", total[2], ")")
  invisible(r)
}

odds_ratio <- function(casos, total, nombres = c("Grupo 1", "Grupo 2"), cola = "dos", evento = "el evento") {
  .alt(cola); .revisar_conteos(casos, total)
  no <- total - casos; od <- casos / no; pr <- casos / total; n1 <- nombres[1]; n2 <- nombres[2]
  r <- .razon(log(od[1] / od[2]), sqrt(sum(1 / casos) + sum(1 / no)), cola)
  .titulo("ODDS RATIO (razón de chances)")
  .hip_razon("OR", "el odds", n1, n2, cola)
  cat("\nEvento: ", evento, "\n", n1, ": ", casos[1], " con el evento y ", no[1], " sin él, odds = ", .num(od[1]), "\n",
      n2, " (referencia): ", casos[2], " con el evento y ", no[2], " sin él, odds = ", .num(od[2]),
      "\n\nOR = ", .num(r$est), "   IC 95%: ", .ic(r$ci, cola, .num), "   p ", .p(r$p), "\n\nQué dice:\n", sep = "")
  .linea("- El odds es cuántas personas tienen el evento por cada una que no lo tiene.")
  .linea("- El odds en ", n1, " es ", .num(r$est), " veces el de ", n2, ": un ", .pct(abs(1 - r$est), 0),
         if (r$est < 1) " menor." else " mayor.")
  .cierre_razon(r, cola)
  if (max(pr) > 0.1) .linea("- Ojo: el evento es frecuente (más de 10%), así que el OR exagera. El riesgo relativo es ",
                            .num(pr[1] / pr[2]), ". No leas el OR como \"veces más probable\".")
  if (min(casos, no) < 5) .linea("- Ojo: hay pocos casos. Confirma con fisher.test().")
  .codigo("(", casos[1], " / ", no[1], ") / (", casos[2], " / ", no[2], ")")
  invisible(r)
}

# regresion_logistica(base$termino == "Sí", c("grupo", "edad"), base)
regresion_logistica <- function(evento, variables, base, nombre = "el evento") {
  d <- base[, variables, drop = FALSE]; nom <- names(d); d$evento_1 <- as.integer(evento)
  n0 <- nrow(d); d <- na.omit(d)
  if (nrow(d) < n0) cat("Aviso: se dejaron fuera", n0 - nrow(d), "casos con datos perdidos.\n")
  if (length(unique(d$evento_1)) < 2) stop("El evento le pasó a todos o a nadie.", call. = FALSE)
  for (v in nom) if (!is.numeric(d[[v]])) d[[v]] <- droplevels(factor(d[[v]]))
  m <- suppressWarnings(glm(.f("evento_1", nom), family = binomial, data = d))
  co <- summary(m)$coefficients; ic <- exp(confint.default(m))[rownames(co), , drop = FALSE]
  .titulo("ODDS RATIO AJUSTADO (regresión logística)")
  .hipotesis("cada variable no se relaciona con el evento (OR = 1)", "la variable se relaciona con el evento")
  cat("\nEvento: ", nombre, "   Con el evento: ", sum(d$evento_1), " de ", nrow(d), "\n\n", sep = "")
  k <- rownames(co) != "(Intercept)"
  print(data.frame(variable = rownames(co)[k], OR = .num(exp(co[k, 1])), IC95 = paste(.num(ic[k, 1]), "a", .num(ic[k, 2])),
                   p = ifelse(co[k, 4] < .001, "<0,001", .num(co[k, 4], 3))), row.names = FALSE)
  cat("\nQué dice:\n")
  for (v in rownames(co)[k]) {
    o <- exp(co[v, 1]); num <- gsub("`", "", v) %in% nom && is.numeric(d[[gsub("`", "", v)]])
    .linea("- ", v, ": ", if (num) "por cada unidad más, " else "frente a la categoría de referencia, ",
           "el odds es un ", .pct(abs(1 - o), 1), if (o < 1) " menor" else " mayor",
           if (sum(k) > 1) ", manteniendo igual lo demás", if (co[v, 4] < .05) " (significativo)." else " (no significativo).")
  }
  for (v in nom) if (is.factor(d[[v]])) .linea("- Referencia de ", v, ": ", levels(d[[v]])[1], ".")
  if (any(co[, 2] > 10) || !m$converged) .linea("- Ojo: el modelo es inestable. Hay una categoría donde el evento le pasa a casi todos o a casi nadie.")
  if (min(sum(d$evento_1), sum(1 - d$evento_1)) < 10 * sum(k)) .linea("- Ojo: hay pocos eventos para tantas variables (regla general: 10 por variable).")
  .linea("- El OR no es lo mismo que \"veces más probable\", y ajustar no prueba causa.")
  .codigo("glm(evento ~ x1 + x2, family = binomial, data = base)")
  invisible(m)
}

# hazard_ratio(base$semanas, base$termino == "No", base$grupo, referencia = "Control")
hazard_ratio <- function(tiempo, evento, grupo, referencia = NULL, cola = "dos", nombre = "el evento") {
  .alt(cola); .numerica(tiempo, "El tiempo")
  .necesita("survival", "Sin él no se puede calcular el hazard ratio.")
  d <- data.frame(tiempo, evento = as.integer(evento), grupo = factor(grupo)); n0 <- nrow(d); d <- na.omit(d)
  if (nrow(d) < n0) cat("Aviso: se dejaron fuera", n0 - nrow(d), "casos con datos perdidos.\n")
  d$grupo <- droplevels(d$grupo)
  if (nlevels(d$grupo) != 2) stop("El hazard ratio de este menú compara dos grupos.", call. = FALSE)
  if (any(d$tiempo < 0)) stop("Hay tiempos negativos.", call. = FALSE)
  if (is.null(referencia)) referencia <- levels(d$grupo)[2]
  d$grupo <- relevel(d$grupo, ref = referencia); n2 <- levels(d$grupo)[1]; n1 <- levels(d$grupo)[2]
  ev <- tapply(d$evento, d$grupo, sum); tot <- table(d$grupo)
  if (any(ev == 0)) stop("En un grupo no ocurrió ningún evento: el hazard ratio no se puede calcular bien.", call. = FALSE)
  m <- survival::coxph(survival::Surv(tiempo, evento) ~ grupo, data = d)
  r <- .razon(unname(coef(m)), sqrt(vcov(m)[1, 1]), cola)
  .titulo("HAZARD RATIO (regresión de Cox)")
  .hip_razon("HR", "el hazard", n1, n2, cola)
  cat("\nEvento: ", nombre, "\n", n1, ": ", ev[2], " eventos en ", tot[2], " personas\n",
      n2, " (referencia): ", ev[1], " eventos en ", tot[1], " personas",
      "\n\nHR = ", .num(r$est), "   IC 95%: ", .ic(r$ci, cola, .num), "   p ", .p(r$p), "\n\nQué dice:\n", sep = "")
  .linea("- El hazard es la velocidad con que va ocurriendo el evento entre quienes todavía no lo han tenido.")
  .linea("- En ", n1, " esa velocidad es un ", .pct(abs(1 - r$est), 0), if (r$est < 1) " menor" else " mayor", " que en ", n2, ".")
  .cierre_razon(r, cola)
  zph <- tryCatch(survival::cox.zph(m)$table[1, "p"], error = function(e) NA)
  if (!is.na(zph)) .linea("- Supuesto: que la razón sea estable en el tiempo. ",
    if (zph < 0.05) paste0("Aquí no se cumple bien (p ", .p(zph), "): un solo HR no resume lo que pasa.")
    else paste0("No hay señales de que falle (p ", .p(zph), ")."))
  .linea("- No es un riesgo relativo: no dice cuántas personas tuvieron el evento, sino a qué ritmo.")
  if (sum(ev) < 10) .linea("- Ojo: hay menos de 10 eventos. El resultado es muy inestable.")
  .codigo("survival::coxph(Surv(tiempo, evento) ~ grupo, data = base)")
  invisible(m)
}

# ---------- 6. Relaciones ----------

# correlacion(base$horas, base$notas)     metodo = "spearman" si no es una recta
correlacion <- function(x, y, metodo = "pearson") {
  .numerica(x, "x"); .numerica(y, "y"); ok <- complete.cases(x, y)
  if (any(!ok)) cat("Aviso: se dejaron fuera", sum(!ok), "casos con datos perdidos.\n")
  r <- suppressWarnings(cor.test(x[ok], y[ok], method = metodo)); v <- unname(r$estimate)
  .titulo(paste0("CORRELACIÓN (", metodo, ")"))
  cat("r = ", .num(v), "   p ", .p(r$p.value), "   casos = ", sum(ok), sep = "")
  if (!is.null(r$conf.int)) cat("   IC 95%:", .num(r$conf.int[1]), "a", .num(r$conf.int[2]))
  cat("\n\nQué dice:\n")
  .linea("- Relación ", if (v > 0) "positiva: cuando una sube, la otra tiende a subir."
         else "negativa: cuando una sube, la otra tiende a bajar.")
  .linea("- Tamaño del efecto: ", .tamano(v, c(.1, .3, .5)), ".")
  if (metodo == "pearson") .linea("- Comparten un ", .pct(v^2), " de la variación (r al cuadrado).")
  .frase_p(r$p.value, "no hubiera relación en la población")
  .linea("- Correlación no es causa. Mira siempre el gráfico con dispersion().")
  .codigo("cor.test(x, y, method = \"", metodo, "\")")
  invisible(r)
}

# regresion(notas ~ horas + edad, base)
regresion <- function(formula, base) {
  d <- .datos_formula(formula, base); .numerica(d[[1]], "El resultado")
  m <- lm(formula, data = base); s <- summary(m); ic <- confint(m); co <- s$coefficients
  f <- s$fstatistic; pg <- unname(pf(f[1], f[2], f[3], lower.tail = FALSE))
  .titulo("REGRESIÓN LINEAL")
  print(data.frame(variable = rownames(co), b = .num(co[, 1]),
                   IC95 = paste(.num(ic[rownames(co), 1]), "a", .num(ic[rownames(co), 2])),
                   p = ifelse(co[, 4] < .001, "<0,001", .num(co[, 4], 3))), row.names = FALSE)
  cat("\nR² = ", .num(s$r.squared, 3), "   R² ajustado = ", .num(s$adj.r.squared, 3),
      "   p del modelo ", .p(pg), "   casos = ", nobs(m), "\n\nQué dice:\n", sep = "")
  .linea("- El modelo explica un ", .pct(s$r.squared), " de la variación de ", names(d)[1], ".")
  for (v in setdiff(rownames(co), "(Intercept)")) {
    es_num <- v %in% names(d) && is.numeric(d[[v]])
    .linea("- ", v, ": ", if (es_num) "por cada unidad más, " else "frente a la categoría de referencia, ",
           names(d)[1], if (co[v, 1] >= 0) " sube " else " baja ", .num(abs(co[v, 1])),
           if (nrow(co) > 2) ", manteniendo igual lo demás" else "",
           if (co[v, 4] < .05) " (significativo)." else " (no significativo).")
  }
  .linea("- Controlar por variables no prueba causa: pueden faltar otras.")
  .codigo("summary(lm(", paste(deparse(formula), collapse = ""), ", data = base))")
  invisible(m)
}

# regresion_jerarquica(notas ~ edad, notas ~ edad + horas, base)
regresion_jerarquica <- function(paso1, paso2, base) {
  if (!all(all.vars(paso1) %in% all.vars(paso2)))
    stop("El paso 2 debe incluir todas las variables del paso 1.", call. = FALSE)
  d <- .datos_formula(paso2, base)
  b <- base[complete.cases(base[, all.vars(paso2), drop = FALSE]), ]
  m1 <- lm(paso1, b); m2 <- lm(paso2, b); a <- anova(m1, m2)
  r1 <- summary(m1)$r.squared; r2 <- summary(m2)$r.squared; p <- a[2, "Pr(>F)"]
  f2 <- (r2 - r1) / (1 - r2)
  .titulo("REGRESIÓN JERÁRQUICA")
  cat("Paso 1: R² = ", .num(r1, 3), "\nPaso 2: R² = ", .num(r2, 3), "\nCambio: ", .num(r2 - r1, 3),
      "   F(", a[2, "Df"], ", ", a[2, "Res.Df"], ") = ", .num(a[2, "F"]), "   p ", .p(p),
      "   f² = ", .num(f2, 3), "\n\nQué dice:\n", sep = "")
  .linea("- Lo que agregaste en el paso 2 explica ", .num(100 * (r2 - r1), 1),
         " puntos porcentuales más de la variación, después de considerar el paso 1.")
  .frase_p(p, "lo agregado no aportara nada en la población")
  .linea("- Tamaño del aporte: ", .tamano(f2, c(.02, .15, .35)), ".")
  .codigo("anova(lm(paso1, base), lm(paso2, base))")
  invisible(list(paso1 = m1, paso2 = m2))
}

# ---------- 7. Tamaño de muestra ----------

# muestra(626)     muestra(2947, error = 0.05)     muestra() si la población es enorme
muestra <- function(poblacion = Inf, error = 0.05, confianza = 0.95, p = 0.5) {
  if (error >= 1) stop("Escribe el error como proporción: 0.05, no 5.", call. = FALSE)
  z <- qnorm(1 - (1 - confianza) / 2); n0 <- z^2 * p * (1 - p) / error^2
  n <- ceiling(n0 / (1 + (n0 - 1) / poblacion))
  .linea("Necesitas ", n, " encuestas, con ", .pct(confianza, 0), " de confianza y ±",
         .num(100 * error, 1), " puntos de error.")
  .linea("Ese error vale para el total, no para cada región o subgrupo.")
  .codigo("n0 <- 1.96^2 * 0.5 * 0.5 / 0.05^2;  n0 / (1 + (n0 - 1) / N)")
  invisible(n)
}

# ---------- 8. Gráficos ----------

.azul <- "#2F6DB5"; .naranjo <- "#E07B39"

histograma <- function(x, titulo = "Distribución", eje = "Valor") {
  x <- .sin_na(.numerica(x))
  hist(x, col = .azul, border = "white", main = titulo, xlab = eje, ylab = "Casos", las = 1)
  abline(v = mean(x), col = .naranjo, lwd = 3); abline(v = median(x), lwd = 3, lty = 2)
  mtext(paste0("Media: ", .num(mean(x), 1), " (línea naranja)     Mediana: ", .num(median(x), 1),
               " (línea negra cortada)"), side = 3, line = 0.3, cex = 0.85)
  .linea("Qué mirar: si es una campana, si tiene dos jorobas y si hay valores muy lejos.")
  .codigo("hist(x)")
}

barras <- function(x, titulo = "Porcentaje por categoría") {
  x <- .sin_na(x); p <- 100 * prop.table(table(x))
  b <- barplot(p, col = .azul, border = NA, main = titulo, ylab = "Porcentaje", las = 1,
               ylim = c(0, max(p) * 1.15))
  text(b, p, paste0(.num(p, 1), "%"), pos = 3)
  .linea("Qué mirar: qué categoría concentra más casos.")
  .codigo("barplot(prop.table(table(x)))")
}

cajas <- function(formula, base, titulo = "Comparación por grupo") {
  d <- .datos_formula(formula, base); .numerica(d[[1]], "El resultado"); g <- factor(d[[2]])
  boxplot(d[[1]] ~ g, col = "#BBD3EC", main = titulo, xlab = names(d)[2], ylab = names(d)[1], las = 1)
  points(seq_len(nlevels(g)), tapply(d[[1]], g, mean), pch = 19, col = .naranjo, cex = 1.4)
  .linea("Qué mirar: la línea negra es la mediana, el punto naranjo la media, la caja el 50% ",
         "central, y los puntos sueltos son posibles casos extremos.")
  .codigo("boxplot(", deparse(formula), ", data = base)")
}

dispersion <- function(formula, base, titulo = "Relación entre dos variables") {
  d <- .datos_formula(formula, base); .numerica(d[[1]], "La primera"); .numerica(d[[2]], "La segunda")
  plot(d[[2]], d[[1]], pch = 19, col = .azul, main = titulo, xlab = names(d)[2], ylab = names(d)[1], las = 1)
  abline(lm(d[[1]] ~ d[[2]]), col = .naranjo, lwd = 3)
  .linea("Qué mirar: si los puntos siguen la recta, forman una curva, o hay un caso que arrastra todo.")
  .codigo("plot(y ~ x, data = base); abline(lm(y ~ x, data = base))")
}

torta <- function(x, titulo = "Distribución por categoría") {
  x <- .sin_na(x); t <- table(x); p <- prop.table(t)
  col <- colorRampPalette(c(.azul, "#DCE8F5"))(length(t))
  op <- par(mar = c(1, 1, 3, 1)); on.exit(par(op))
  pie(t, radius = 0.95, labels = paste0(names(t), " ", .pct(p)), col = col, border = "white",
      main = titulo, clockwise = TRUE)
  .linea("Qué mirar: la parte de cada categoría en el total. Con más de 5 categorías, usa barras.")
  .codigo("pie(table(x))")
}

# linea(crianza ~ sesiones, base)   Promedio del resultado en cada valor de la otra variable
linea <- function(formula, base, titulo = "Promedio en cada punto") {
  d <- .datos_formula(formula, base); .numerica(d[[1]], "El resultado")
  m <- tapply(d[[1]], d[[2]], mean); m <- m[!is.na(m)]
  eje <- if (is.numeric(d[[2]])) as.numeric(names(m)) else seq_along(m)
  plot(eje, m, type = "o", pch = 19, lwd = 3, col = .azul, main = titulo, xaxt = "n",
       xlab = names(d)[2], ylab = paste("Promedio de", names(d)[1]), las = 1)
  axis(1, at = eje, labels = names(m))
  .linea("Qué mirar: si sube, baja o cambia de dirección. Sirve para años, meses o sesiones, ",
         "que tienen un orden.")
  .codigo("m <- tapply(base$y, base$x, mean); plot(m, type = \"o\")")
}

# ---------- 9. Sintaxis: anota lo que haces en el menú ----------

.sesion <- new.env()
.sesion$pasos <- list(); .sesion$carga <- character(0)
.sesion$factores <- character(0); .sesion$usadas <- character(0); .sesion$guardada <- TRUE; .sesion$filtro <- NULL

.reiniciar <- function(carga, factores = NULL) {
  .sesion$pasos <- list(); .sesion$carga <- carga; .sesion$usadas <- character(0)
  .sesion$factores <- if (is.null(factores)) character(0) else factores
  .sesion$guardada <- TRUE; .sesion$filtro <- NULL
}

# Hace el análisis y, si resulta, anota su código
.hacer <- function(titulo, codigo, analisis) {
  force(analisis)
  .sesion$pasos <- c(.sesion$pasos, list(c(paste0("# ", length(.sesion$pasos) + 1, ". ", titulo), codigo, "")))
  .sesion$guardada <- FALSE
  invisible(analisis)
}

.nom <- function(v) vapply(v, function(i) paste(deparse(as.name(i), backtick = TRUE), collapse = ""), "", USE.NAMES = FALSE)
.ref <- function(v) paste0("base$", .nom(v))
.txt <- function(s) encodeString(s, quote = "\"")
.fcod <- function(f) paste(trimws(deparse(f, width.cutoff = 500)), collapse = " ")
.cols <- function(v) paste0("c(", paste(.txt(v), collapse = ", "), ")")

.armar_sintaxis <- function() {
  fac <- .sesion$factores[names(.sesion$factores) %in% .sesion$usadas]
  carga <- .sesion$carga; activas <- grepl("^base <- ", carga)
  paq <- unique(unlist(regmatches(carga[activas], gregexpr("(foreign|haven|readxl)(?=::)", carga[activas], perl = TRUE))))
  carga[activas] <- gsub("(foreign|haven|readxl)::", "", carga[activas])
  if (identical(carga, "practica")) carga <- c("# Base inventada, solo para practicar",
    "source(\"https://raw.githubusercontent.com/gmi2027/MFX/main/stt.R\", encoding = \"UTF-8\")", "base <- base_ejemplo()")
  pasos <- unlist(.sesion$pasos); copia <- endsWith(pasos, .copia)
  if (any(grepl("coxph(", pasos, fixed = TRUE))) paq <- c(paq, "survival")
  if (!any(grepl("base_completa", pasos[!copia], fixed = TRUE))) pasos <- pasos[!copia]   # sin filtros no hace falta
  enc2utf8(c("# Prueba de datos 1", "# Hecha con apoyo de stt.R, mi menú de funciones", "",
    if (length(paq) > 0) c("# Paquetes: los instala solo si faltan", paste0("if (!requireNamespace(\"", paq, "\", quietly = TRUE)) install.packages(\"", paq, "\")"),
                           paste0("library(", paq, ")"), ""),
    "# Abrir la base", carga,
    if (length(fac) > 0) c("", "# Poner las etiquetas a las categorías", unname(fac)),
    if (any(grepl("base_completa", pasos, fixed = TRUE))) c("", "base_completa <- base   # copia con todos los casos"), "",
    pasos))
}

.escribir <- function(l, archivo) {
  con <- file(archivo, open = "wb"); on.exit(close(con)); writeLines(l, con, useBytes = TRUE)
}

# Abre la sintaxis en una pestaña nueva de script. No guarda ningún archivo tuyo.
ver_sintaxis <- function() {
  if (length(.sesion$pasos) == 0) { cat("\nTodavía no hay pasos anotados.\n"); return(invisible()) }
  l <- .armar_sintaxis(); texto <- paste(l, collapse = "\n"); ok <- FALSE
  if (interactive()) {
    if (.instalado("rstudioapi")) ok <- tryCatch({ if (rstudioapi::isAvailable()) { rstudioapi::documentNew(texto, type = "r"); TRUE } else FALSE }, error = function(e) FALSE)
    if (!ok) ok <- tryCatch({ get(".rs.api.documentNew")("r", texto, 0, 0, FALSE); TRUE }, error = function(e) FALSE)
    if (!ok) ok <- tryCatch({ f <- tempfile("sintaxis_", fileext = ".R"); .escribir(l, f); utils::file.edit(f); TRUE }, error = function(e) FALSE)
  }
  .sesion$guardada <- TRUE
  if (ok) cat("\nListo: tu sintaxis está en una pestaña nueva, arriba de la consola.\n")
  else cat("\nEsta es tu sintaxis. Cópiala y pégala en un script nuevo (Ctrl + Shift + N):\n\n", texto, "\n", sep = "")
  invisible(l)
}

# Solo si quieres un archivo:  guardar_sintaxis("mi_analisis.R")
guardar_sintaxis <- function(archivo = paste0("sintaxis_", format(Sys.time(), "%Y-%m-%d_%H%M%S"), ".R")) {
  if (length(.sesion$pasos) == 0) { cat("\nTodavía no hay pasos anotados.\n"); return(invisible()) }
  .escribir(.armar_sintaxis(), archivo); .sesion$guardada <- TRUE
  cat("\nListo: guardé", length(.sesion$pasos), "pasos en\n ", normalizePath(archivo, winslash = "/"), "\n")
  invisible(archivo)
}

# ---------- 10. Menú paso a paso ----------

.leer <- function(texto) {
  if (interactive()) return(trimws(readline(texto)))
  cat(texto); r <- readLines(getOption("mf.entrada"), n = 1)
  if (length(r) == 0) r <- "0"
  cat(r, "\n"); trimws(r)
}

.elegir <- function(pregunta, opciones, salida = "Volver") {
  repeat {
    cat("\n", pregunta, "\n", sep = "")
    cat(paste0("  ", seq_along(opciones), ". ", opciones), sep = "\n")
    cat("  0. ", salida, "\n", sep = "")
    n <- suppressWarnings(as.numeric(.leer("Escribe el número: ")))
    if (!is.na(n) && n %in% 0:length(opciones)) return(n)
    cat("Esa opción no existe. Escribe solo el número.\n")
  }
}

.volver <- function() stop(structure(class = c("volver", "error", "condition"),
                                     list(message = "volver", call = NULL)))

# Muestra las categorías de una variable:  Control / Taller
.ver_grupos <- function(x) {
  g <- levels(droplevels(factor(x)))
  paste0(paste(head(g, 4), collapse = " / "), if (length(g) > 4) " / ..." else "")
}

.elegir_variable <- function(base, tipo, pregunta, sin = NULL, grupos = NULL) {
  es_num <- vapply(base, is.numeric, TRUE)
  k <- vapply(base, function(x) length(unique(x[!is.na(x)])), 0L)
  sirve <- switch(tipo, numerica = es_num, categorica = (!es_num | k <= 10) & k >= 2,
                  cualquiera = rep(TRUE, length(base)))
  if (!is.null(grupos)) sirve <- sirve & k >= grupos[1] & k <= grupos[2]
  v <- setdiff(names(base)[sirve], sin)
  if (length(v) == 0) stop("La base no tiene una variable que sirva para eso. Prueba con revisar(base).", call. = FALSE)
  op <- .con_descripcion(base, v)
  if (tipo == "categorica") op <- paste0(op, "  (", vapply(v, function(i) .ver_grupos(base[[i]]), ""), ")")
  n <- .elegir(pregunta, op)
  if (n == 0) .volver()
  .sesion$usadas <- c(.sesion$usadas, v[n])
  v[n]
}

# SPSS y Stata: con etiquetas = TRUE lee "Mujer"; con FALSE lee el código, por ejemplo 2.
.abrir_etiquetada <- function(archivo, ext, etiquetas) {
  programa <- if (ext == "sav") "SPSS" else "Stata"
  b <- NULL; ruta <- .txt(normalizePath(archivo, winslash = "/", mustWork = FALSE))
  carga <- if (ext == "sav")
    paste0("base <- foreign::read.spss(", ruta, ", to.data.frame = TRUE, use.value.labels = FALSE)")
    else paste0("base <- foreign::read.dta(", ruta, ", convert.factors = FALSE)")
  if (requireNamespace("foreign", quietly = TRUE)) b <- tryCatch(suppressWarnings(
    if (ext == "sav") foreign::read.spss(archivo, to.data.frame = TRUE, use.value.labels = FALSE)
    else foreign::read.dta(archivo, convert.factors = FALSE)), error = function(e) NULL)
  if (!is.null(b)) {
    if (ext == "sav") {
      largas <- attr(b, "variable.labels")[names(b)]
      et <- lapply(b, attr, "value.labels")
    } else {
      largas <- attr(b, "var.labels"); tab <- attr(b, "label.table")
      et <- lapply(attr(b, "val.labels"), function(n) if (nzchar(n)) tab[[n]])
    }
  } else {
    .necesita("haven", paste0("Salida: guarda el archivo como CSV desde ", programa, " y abre ese."))
    b <- tryCatch(if (ext == "sav") haven::read_sav(archivo) else haven::read_dta(archivo),
                  error = function(e) stop("No pude leer ese archivo. Puede estar dañado o no ser de ",
                                           programa, ".", call. = FALSE))
    carga <- paste0("base <- as.data.frame(haven::zap_labels(haven::read_", ext, "(", ruta, ")))")
    largas <- vapply(b, function(x) { l <- attr(x, "label", exact = TRUE); if (is.null(l)) "" else l }, "")
    et <- lapply(b, attr, "labels", exact = TRUE)
    b <- as.data.frame(haven::zap_formats(haven::zap_label(haven::zap_labels(b))))
  }
  parciales <- character(0); nom <- names(b); factores <- character(0)
  limpia <- "base[] <- lapply(base, function(x) if (is.character(x)) { x <- trimws(x); replace(x, x == \"\", NA) } else x)"
  for (i in seq_along(nom)) {
    x <- b[[i]]; e <- et[[i]]; e <- e[!is.na(e)]; attr(x, "value.labels") <- NULL
    if (is.character(x)) { x <- trimws(x); x[x == ""] <- NA }
    if (length(e) > 0 && !all(is.na(x))) {
      cod <- trimws(as.character(e))
      o <- if (is.numeric(x)) order(as.numeric(cod)) else seq_along(cod)
      todas <- all(as.character(x[!is.na(x)]) %in% cod)
      if (todas && etiquetas) {
        usa <- cod[o] %in% as.character(x); lev <- cod[o][usa]
        lab <- make.unique(trimws(names(e)[o]))[usa]
        factores[nom[i]] <- paste0(.ref(nom[i]), " <- factor(", .ref(nom[i]), ", levels = c(",
                                   paste(if (is.numeric(x)) lev else .txt(lev), collapse = ", "),
                                   "), labels = ", .cols(lab), ")")
        x <- factor(as.character(x), levels = lev, labels = lab)
      }
      if (!todas) parciales <- c(parciales, nom[i])
    }
    b[[i]] <- x
  }
  b <- data.frame(b, check.names = FALSE)
  attr(b, "carga") <- c(carga, if (any(vapply(b, is.character, TRUE))) limpia)
  attr(b, "factores") <- factores
  attr(b, "descripcion") <- setNames(trimws(as.character(largas)), nom)
  if (length(parciales) > 0)
    .linea("Ojo: en estas variables solo algunos valores tienen etiqueta: ", paste(parciales, collapse = ", "),
           ". Revisa si hay códigos como 99 (no responde): contarían como números reales.")
  b
}

# Agrega la descripción que trae SPSS o Stata:  "p1: Edad de la persona"
.con_descripcion <- function(base, v) {
  d <- attr(base, "descripcion")[v]
  if (is.null(d)) return(v)
  ifelse(is.na(d) | d == "" | d == v, v, paste0(v, ": ", substr(d, 1, 60)))
}

abrir <- function(archivo = file.choose(), etiquetas = TRUE) {
  ext <- tolower(sub(".*\\.", "", archivo))
  ruta <- .txt(normalizePath(archivo, winslash = "/", mustWork = FALSE))
  if (ext %in% c("xlsx", "xls")) {
    .necesita("readxl", "Salida: abre la planilla en Excel, guárdala como CSV y abre ese archivo.")
    b <- as.data.frame(readxl::read_excel(archivo))
    attr(b, "carga") <- paste0("base <- as.data.frame(readxl::read_excel(", ruta, "))")
  } else if (ext %in% c("csv", "txt")) {
    l <- readLines(archivo, n = 1, warn = FALSE)
    pc <- lengths(regmatches(l, gregexpr(";", l, fixed = TRUE, useBytes = TRUE)))
    co <- lengths(regmatches(l, gregexpr(",", l, fixed = TRUE, useBytes = TRUE)))
    todo <- readLines(archivo, warn = FALSE)
    enc <- if (all(validUTF8(todo))) "UTF-8-BOM" else "latin1"
    b <- if (pc > co) read.csv2(archivo, fileEncoding = enc, na.strings = c("NA", ""))
         else read.csv(archivo, fileEncoding = enc, na.strings = c("NA", ""))
    attr(b, "carga") <- paste0("base <- ", if (pc > co) "read.csv2(" else "read.csv(", ruta,
                               ", fileEncoding = \"", enc, "\", na.strings = c(\"NA\", \"\"))")
  } else if (ext %in% c("sav", "dta")) {
    b <- .abrir_etiquetada(archivo, ext, etiquetas)
  } else stop("Puedo abrir archivos .csv, .xlsx, .xls, .sav (SPSS) y .dta (Stata).", call. = FALSE)
  cat("Base abierta:", nrow(b), "filas y", ncol(b), "columnas.\n")
  b
}

.elegir_base <- function() {
  e <- globalenv()
  b <- Filter(function(n) is.data.frame(get(n, envir = e)), ls(e))
  n <- .elegir("¿Con qué base trabajas?", c(b, "Abrir un archivo (Excel, CSV, SPSS o Stata)", "Base inventada para practicar"), "Salir")
  if (n == 0) return(NULL)
  if (n <= length(b)) {
    x <- get(b[n], envir = e)
    .reiniciar(.carga_abierta(b[n], x))
    return(x)
  }
  if (n == length(b) + 1) {
    a <- file.choose(); et <- TRUE
    if (grepl("\\.(sav|dta)$", a, ignore.case = TRUE)) {
      k <- .elegir("Es de SPSS o Stata. ¿Cómo leo las respuestas?",
                   c("Con sus etiquetas (Mujer, Hombre): sirve para categorías",
                     "Con sus números (1, 2): sirve para promediar escalas"), "Salir")
      if (k == 0) return(NULL)
      et <- k == 1
    }
    x <- abrir(a, et); .reiniciar(attr(x, "carga"), attr(x, "factores"))
    return(x)
  }
  .reiniciar("practica")
  base_ejemplo()
}

.carga_abierta <- function(nombre, x) {
  c(paste0("# Esta base ya estaba abierta en R como ", nombre, ". Ábrela antes de correr esto."),
    if (!is.null(attr(x, "carga"))) paste("#  ", attr(x, "carga")), paste("base <-", nombre))
}

.f <- function(y, x) reformulate(paste0("`", x, "`"), response = as.name(y))

.hacer_frecuencias <- function(b, v) {
  x <- b[[v]]; r <- .ref(v); tr <- is.numeric(x) && length(unique(x[!is.na(x)])) > 10
  .hacer(paste("Tabla de frecuencias de", v),
         c(paste0("tabla <- table(", if (tr) paste0("cut(", r, ", pretty(", r, ", 6), include.lowest = TRUE)") else r, ")"),
           "tabla", "round(100 * prop.table(tabla), 1)   # porcentajes"), frecuencias(x))
}

.menu_descriptivo <- function(b) {
  v <- .elegir_variable(b, "cualquiera", "¿Qué variable quieres describir?"); r <- .ref(v); x <- b[[v]]
  num <- is.numeric(x)
  n <- .elegir("¿Qué necesitas?", if (num) c("Todos los descriptivos", "Media", "Mediana", "Moda",
                                             "Tabla de frecuencias y porcentajes")
                                  else c("Tabla de frecuencias y porcentajes", "Moda"))
  if (n == 0) .volver()
  que <- if (num) c("todos", "media", "mediana", "moda", "frec")[n] else c("frec", "moda")[n]
  switch(que,
    todos = .hacer(paste("Descriptivos de", v),
                   c(paste0("summary(", r, ")"), paste0("sd(", r, ", na.rm = TRUE)"),
                     paste0("t.test(", r, ")$conf.int   # IC 95% de la media")), descriptivos(x)),
    media = .hacer(paste("Media de", v), paste0("mean(", r, ", na.rm = TRUE)"), media(x)),
    mediana = .hacer(paste("Mediana de", v), paste0("median(", r, ", na.rm = TRUE)"), mediana(x)),
    moda = .hacer(paste("Moda de", v, "(el primero de la lista)"),
                  paste0("sort(table(", r, "), decreasing = TRUE)"), moda(x)),
    frec = .hacer_frecuencias(b, v))
}

.categoria <- function(x) droplevels(if (is.factor(x)) x else factor(x))

# Tabla de contingencia. porcentaje: "fila", "columna", "total", "todos" o "ninguno"
contingencia <- function(filas, columnas, porcentaje = "fila", nombres = c("Filas", "Columnas")) {
  if (!porcentaje %in% c("fila", "columna", "total", "todos", "ninguno"))
    stop("porcentaje debe ser \"fila\", \"columna\", \"total\", \"todos\" o \"ninguno\".", call. = FALSE)
  ok <- complete.cases(filas, columnas)
  if (any(!ok)) cat("Aviso: se dejaron fuera", sum(!ok), "casos con datos perdidos.\n")
  t <- table(.categoria(filas[ok]), .categoria(columnas[ok]))
  if (length(t) == 0) stop("No quedan datos válidos.", call. = FALSE)
  if (max(dim(t)) > 30) stop("Hay más de 30 categorías. Agrúpalas antes de cruzarlas.", call. = FALSE)
  .titulo("TABLA DE CONTINGENCIA")
  cat("Filas: ", nombres[1], "   Columnas: ", nombres[2], "\n\nCasos:\n", sep = "")
  con_total <- addmargins(t, FUN = list(Total = sum), quiet = TRUE); print(unclass(con_total))
  ver <- function(titulo, p) { cat("\n", titulo, ":\n", sep = ""); print(noquote(array(.pct(p), dim(p), dimnames(p)))) }
  quiero <- function(q) porcentaje %in% c(q, "todos")
  if (quiero("fila")) {
    p <- cbind(prop.table(t, 1), Total = 1); ver("Porcentaje por fila (cada fila suma 100%)", p)
  }
  if (quiero("columna")) {
    p <- rbind(prop.table(t, 2), Total = 1); ver("Porcentaje por columna (cada columna suma 100%)", p)
  }
  if (quiero("total")) ver("Porcentaje del total (toda la tabla suma 100%)", con_total / sum(t))
  if (porcentaje != "ninguno") {
    a <- rownames(t)[1]; z <- colnames(t)[1]
    cat("\nCómo se lee:\n")
    if (quiero("fila")) .linea("- Por fila: de quienes tienen ", nombres[1], " = ", a, ", el ", .pct(t[1, 1] / sum(t[1, ])), " tiene ", nombres[2], " = ", z, ".")
    if (quiero("columna")) .linea("- Por columna: de quienes tienen ", nombres[2], " = ", z, ", el ", .pct(t[1, 1] / sum(t[, 1])), " tiene ", nombres[1], " = ", a, ".")
    if (quiero("total")) .linea("- Del total: el ", .pct(t[1, 1] / sum(t)), " de todos los casos tiene ", nombres[1], " = ", a, " y ", nombres[2], " = ", z, ".")
  }
  .linea("- Esta tabla solo describe. Para saber si la relación es más que azar, haz un chi cuadrado.")
  .codigo("addmargins(table(x, y))")
  invisible(t)
}

# Casos, promedio, mediana y desviación de un número en cada grupo
promedios_por_grupo <- function(formula, base) {
  d <- .datos_formula(formula, base); y <- .numerica(d[[1]]); g <- .categoria(d[[2]])
  if (nlevels(g) > 30) stop("Hay más de 30 grupos. Agrúpalos antes.", call. = FALSE)
  .titulo("PROMEDIOS POR GRUPO")
  cat(names(d)[1], "según", names(d)[2], "\n\n")
  f <- function(h) c(tapply(y, g, h), Total = h(y))
  t <- data.frame(grupo = c(levels(g), "Total"), casos = f(length), media = .num(f(mean)), mediana = .num(f(median)),
                  desviacion = .num(f(sd)), row.names = NULL)
  print(t, row.names = FALSE)
  .linea("\n- Esta tabla solo describe. Para saber si la diferencia es más que azar, usa Inferencia.")
  .codigo("aggregate(", deparse(formula), ", data = base, FUN = mean)")
  invisible(t)
}

.menu_tablas <- function(b) {
  n <- .elegir("¿QUÉ TABLA?", c("Frecuencias: una variable", "Contingencia: cruzar dos categorías. Por ejemplo, sexo y región",
                                "Promedios por grupo: un número según una categoría. Por ejemplo, edad según sexo"))
  if (n == 0) .volver()
  if (n == 1) {
    v <- .elegir_variable(b, "cualquiera", "¿Qué variable?"); return(.hacer_frecuencias(b, v))
  }
  if (n == 3) {
    y <- .elegir_variable(b, "numerica", "¿Qué número quieres resumir?")
    g <- .elegir_variable(b, "categorica", "¿Según qué grupos?", sin = y)
    return(.hacer(paste("Promedios de", y, "según", g),
      c(paste0("aggregate(", .fcod(.f(y, g)), ", data = base,"),
        "          FUN = function(x) c(casos = length(x), media = mean(x), mediana = median(x), desviacion = sd(x)))"),
      promedios_por_grupo(.f(y, g), b)))
  }
  a <- .elegir_variable(b, "categorica", "¿Qué va en las FILAS? Aquí conviene poner los grupos que comparas.")
  z <- .elegir_variable(b, "categorica", "¿Qué va en las COLUMNAS?", sin = a)
  k <- .elegir("¿QUÉ PORCENTAJE NECESITAS?",
               c(paste0("Por fila: cada categoría de ", a, " suma 100% (lo más usado)"),
                 paste0("Por columna: cada categoría de ", z, " suma 100%"), "Del total de casos", "Todos", "Ninguno, solo los casos"))
  if (k == 0) .volver()
  q <- c("fila", "columna", "total", "todos", "ninguno")[k]
  .hacer(paste("Tabla de contingencia:", a, "y", z),
         c(paste0("tabla <- table(", .ref(a), ", ", .ref(z), ")"), "addmargins(tabla)   # casos, con totales",
           if (k %in% c(1, 4)) "round(100 * prop.table(tabla, 1), 1)   # porcentaje por fila",
           if (k %in% c(2, 4)) "round(100 * prop.table(tabla, 2), 1)   # porcentaje por columna",
           if (k %in% c(3, 4)) "round(100 * prop.table(tabla), 1)      # porcentaje del total"),
         contingencia(b[[a]], b[[z]], q, c(a, z)))
  t <- table(.categoria(b[[a]]), .categoria(b[[z]])); if (min(dim(t)) < 2) return(invisible())
  if (.elegir("¿QUIERES PROBAR SI ESA RELACIÓN ES MÁS QUE AZAR?", c("Sí, hacer el chi cuadrado", "No, solo la tabla")) == 1) .hacer_chi(b, a, z)
}

.elegir_cola <- function(distinto, menor, mayor) {
  n <- .elegir("¿QUÉ HIPÓTESIS QUIERES PROBAR? (decídelo antes de ver los datos)",
               c(paste0(distinto, " (dos colas, es lo habitual)"), paste0(menor, " (una cola, a la izquierda)"),
                 paste0(mayor, " (una cola, a la derecha)")))
  if (n == 0) .volver()
  c("dos", "izquierda", "derecha")[n]
}

.menu_inferencia <- function(b) {
  n <- .elegir("¿QUÉ HIPÓTESIS QUIERES PONER A PRUEBA?",
               c("El PROMEDIO de dos grupos distintos (t de Student)",
                 "El PROMEDIO antes y después, en las mismas personas (t pareada)",
                 "El PROMEDIO de tres o más grupos (ANOVA)",
                 "El PORCENTAJE de dos grupos (prueba de proporciones)",
                 "Un PORCENTAJE contra una meta (prueba de proporciones)",
                 "Si dos categorías están relacionadas (chi cuadrado)"))
  if (n == 0) .volver()
  tipo <- if (n <= 3) "numerica" else "categorica"
  if (n <= 3) {
    if (n == 2) {
      a <- .elegir_variable(b, tipo, "¿Cuál es la medición de ANTES?")
      d <- .elegir_variable(b, tipo, "¿Cuál es la medición de DESPUÉS?", sin = a)
      co <- .elegir_cola("Que el promedio cambió, sin decir hacia dónde", "Que el promedio BAJÓ", "Que el promedio SUBIÓ")
      return(.hacer(paste("t pareada:", a, "y", d),
                    c(paste0("t.test(", .ref(d), ", ", .ref(a), ", paired = TRUE", .alt_cod(co), ")"),
                      paste0("cambio <- na.omit(", .ref(d), " - ", .ref(a), ")"),
                      "mean(cambio) / sd(cambio)   # tamaño del efecto (d)"),
                    comparar_antes_despues(b[[a]], b[[d]], co)))
    }
    y <- .elegir_variable(b, tipo, "¿Qué número quieres comparar? (se comparan los promedios)")
    g <- .elegir_variable(b, "categorica", if (n == 1) "¿Qué grupos quieres comparar? Por ejemplo, hombres y mujeres."
                          else "¿Qué grupos quieres comparar? Por ejemplo, norte, centro y sur.", sin = y,
                          grupos = if (n == 1) c(2, 2) else c(3, 10))
    datos <- c(paste0("datos <- na.omit(base[, ", .cols(c(y, g)), "])"),
               paste0("datos$", .nom(g), " <- factor(datos$", .nom(g), ")"))
    fo <- .fcod(.f(y, g))
    if (n == 1) {
      L <- levels(droplevels(factor(b[[g]][complete.cases(b[[y]], b[[g]])])))
      co <- if (length(L) != 2) "dos" else
        .elegir_cola(paste("Que el promedio es distinto entre", L[1], "y", L[2]),
                     paste("Que", L[1], "tiene un promedio MENOR que", L[2]), paste("Que", L[1], "tiene un promedio MAYOR que", L[2]))
    }
    if (n == 1) .hacer(paste("t de Student:", y, "según", g),
      c(datos, paste0("t.test(", fo, ", data = datos", .alt_cod(co), ")"),
        paste0("n <- tapply(datos$", .nom(y), ", datos$", .nom(g), ", length)"),
        paste0("m <- tapply(datos$", .nom(y), ", datos$", .nom(g), ", mean)"),
        paste0("s <- tapply(datos$", .nom(y), ", datos$", .nom(g), ", sd)"),
        "(m[[1]] - m[[2]]) / sqrt(sum((n - 1) * s^2) / (sum(n) - 2))   # d de Cohen"),
      comparar_medias(.f(y, g), b, co))
    else .hacer(paste("ANOVA:", y, "según", g),
      c(datos, paste0("modelo <- aov(", fo, ", data = datos)"), "summary(modelo)",
        "TukeyHSD(modelo)   # qué grupos difieren (míralo solo si el ANOVA es significativo)",
        "sc <- summary(modelo)[[1]][[\"Sum Sq\"]]", "sc[1] / sum(sc)   # eta cuadrado"),
      comparar_varios(.f(y, g), b))
  } else {
    if (n == 6) return(.cruce(b))
    v <- .elegir_variable(b, tipo, "¿Qué variable?")
    x <- .sin_na(b[[v]]); cat_ <- sort(unique(as.character(x)))
    k <- .elegir("¿El porcentaje de cuál categoría?", cat_)
    if (k == 0) .volver()
    if (n == 4) {
      g <- .elegir_variable(b, "categorica", "¿Qué grupos quieres comparar? Por ejemplo, hombres y mujeres.",
                            sin = v, grupos = c(2, 2))
      ok <- complete.cases(b[[v]], b[[g]]); gr <- droplevels(factor(b[[g]][ok]))
      if (nlevels(gr) != 2) stop("Quedó un solo grupo con datos válidos.", call. = FALSE)
      si <- as.character(b[[v]][ok]) == cat_[k]; L <- levels(gr)
      co <- .elegir_cola(paste("Que el porcentaje es distinto entre", L[1], "y", L[2]),
                         paste("Que", L[1], "tiene un porcentaje MENOR que", L[2]),
                         paste("Que", L[1], "tiene un porcentaje MAYOR que", L[2]))
      return(.hacer(paste0("Proporciones: ", v, " = ", cat_[k], ", según ", g),
        c(paste0("datos <- na.omit(base[, ", .cols(c(v, g)), "])"),
          paste0("casos <- tapply(datos$", .nom(v), " == ", .txt(cat_[k]), ", datos$", .nom(g), ", sum)"),
          paste0("total <- tapply(datos$", .nom(v), ", datos$", .nom(g), ", length)"),
          "round(100 * casos / total, 1)   # porcentaje en cada grupo",
          paste0("prop.test(casos, total", .alt_cod(co), ", correct = FALSE)"),
          "casos[[1]] / total[[1]] / (casos[[2]] / total[[2]])   # riesgo relativo"),
        proporcion(as.vector(tapply(si, gr, sum)), as.vector(table(gr)), nombres = L, cola = co)))
    }
    m <- .leer("Meta en porcentaje, por ejemplo 60 (o aprieta Enter si no hay): ")
    m <- suppressWarnings(as.numeric(sub(",", ".", sub("%", "", m)))) / 100
    if (!is.na(m) && (m <= 0 || m >= 1)) stop("La meta debe estar entre 0 y 100.", call. = FALSE)
    co <- if (is.na(m)) "dos" else .elegir_cola(paste("Que el porcentaje es distinto de", .pct(m)),
                                                paste("Que el porcentaje es MENOR que", .pct(m)),
                                                paste("Que el porcentaje es MAYOR que", .pct(m)))
    .hacer(paste0("Porcentaje de ", v, " = ", cat_[k]),
           c(paste0("casos <- sum(", .ref(v), " == ", .txt(cat_[k]), ", na.rm = TRUE)"),
             paste0("total <- sum(!is.na(", .ref(v), "))"),
             paste0("prop.test(casos, total, ", if (!is.na(m)) paste0("p = ", m, ", "),
                    if (co != "dos") paste0("alternative = \"", .alt(co), "\", "), "correct = FALSE)")),
           proporcion(sum(as.character(x) == cat_[k]), length(x), if (is.na(m)) NULL else m, cola = co))
  }
}

.cruce <- function(b) {
  g <- .elegir_variable(b, "categorica", "¿Qué grupos quieres comparar? Por ejemplo, hombres y mujeres.")
  y <- .elegir_variable(b, "categorica", "¿En qué quieres compararlos? Por ejemplo, si terminaron o no el taller.", sin = g)
  .hacer_chi(b, g, y)
}

.hacer_chi <- function(b, g, y) {
  .hacer(paste("Chi cuadrado:", g, "y", y),
         c(paste0("tabla <- table(", .ref(g), ", ", .ref(y), ")"), "tabla",
           "round(100 * prop.table(tabla, 1), 1)   # porcentaje por fila",
           "prueba <- chisq.test(tabla, correct = FALSE)", "prueba",
           "sqrt(prueba$statistic[[1]] / (sum(tabla) * (min(dim(tabla)) - 1)))   # V de Cramér",
           "prueba$expected   # si hay valores menores a 5, usa fisher.test(tabla)"),
         chi_cuadrado(b[[g]], b[[y]]))
}

.leer_numero <- function(texto) {
  repeat {
    x <- .leer(texto)
    n <- suppressWarnings(as.numeric(gsub("[. ]", "", x)))
    if (!is.na(n) && n >= 0) return(n)
    if (tolower(x) == "v") .volver()
    cat("Escribe solo un número entero, o v para volver.\n")
  }
}

.cola_razon <- function(sigla, que, n1, n2) .elegir_cola(
  paste0("Que ", que, " es distinto entre ", n1, " y ", n2),
  paste0("Que ", que, " es MENOR en ", n1, " que en ", n2, ", ", sigla, " menor a 1"),
  paste0("Que ", que, " es MAYOR en ", n1, " que en ", n2, ", ", sigla, " mayor a 1"))

.menu_riesgo <- function(b) {
  n <- .elegir("¿QUÉ RAZÓN QUIERES CALCULAR?",
    c("Risk ratio (riesgo relativo). El más fácil de explicar. Ej.: con el taller abandona casi la mitad",
      "Odds ratio: compara chances (los que abandonan por cada uno que no). Se ve más grande que el risk ratio",
      "Odds ratio ajustado. Ej.: ¿sigue la diferencia a igual edad y sexo? (regresión logística)",
      "Hazard ratio. Ej.: ¿abandonan más lento, semana a semana? Necesita una variable de tiempo",
      "Tengo solo los números. Ej.: abandonaron 18 de 168 con taller y 31 de 164 sin taller"))
  if (n == 0) .volver()
  if (n == 5) {
    k <- .elegir("¿Cuál calculo con esos números?", c("Risk ratio (riesgo relativo)", "Odds ratio"))
    if (k == 0) .volver()
    a <- .leer_numero("Grupo 1, ¿cuántos tuvieron el evento? "); t1 <- .leer_numero("Grupo 1, ¿cuántas personas en total? ")
    c0 <- .leer_numero("Grupo 2 (referencia), ¿cuántos tuvieron el evento? "); t2 <- .leer_numero("Grupo 2, ¿cuántas personas en total? ")
    .revisar_conteos(c(a, c0), c(t1, t2))
    co <- .cola_razon(c("RR", "OR")[k], c("el riesgo", "el odds")[k], "Grupo 1", "Grupo 2")
    return(.hacer(paste(c("Risk ratio", "Odds ratio")[k], "con números escritos a mano"),
      c(paste0("casos <- c(", a, ", ", c0, ")   # grupo 1, grupo 2 (referencia)"), paste0("total <- c(", t1, ", ", t2, ")"),
        .cod_razon(k, co)), (if (k == 1) riesgo_relativo else odds_ratio)(c(a, c0), c(t1, t2), cola = co)))
  }
  v <- .elegir_variable(b, "categorica", "¿Qué variable dice lo que pasó? Por ejemplo, si terminó o no.")
  cat_ <- levels(droplevels(factor(b[[v]])))
  k <- .elegir("¿Cuál respuesta es el evento que te interesa?", cat_)
  if (k == 0) .volver()
  ev <- cat_[k]; si <- ifelse(is.na(b[[v]]), NA, as.character(b[[v]]) == ev); nom <- paste(v, "=", ev)
  if (n == 3) {
    x <- .elegir_varias(b, v, "¿Con qué variables lo explicas?")
    return(.hacer(paste("Regresión logística:", nom),
      c(paste0("datos <- na.omit(base[, ", .cols(c(v, x)), "])"),
        paste0("datos$evento_1 <- as.integer(datos$", .nom(v), " == ", .txt(ev), ")"),
        paste0("modelo <- glm(", .fcod(.f("evento_1", x)), ", family = binomial, data = datos)"),
        "summary(modelo)", "exp(cbind(OR = coef(modelo), confint.default(modelo)))   # OR e IC 95%"),
      regresion_logistica(si, x, b, nom)))
  }
  if (n == 4) ti <- .elegir_variable(b, "numerica", "¿Qué variable dice el tiempo hasta que pasó, o hasta el último control?", sin = v)
  g <- .elegir_variable(b, "categorica", "¿Qué grupos quieres comparar? Por ejemplo, hombres y mujeres.",
                        sin = c(v, if (n == 4) ti), grupos = c(2, 2))
  ok <- complete.cases(b[, c(v, g, if (n == 4) ti)]); L <- levels(droplevels(factor(b[[g]][ok])))
  if (length(L) != 2) stop("Quedó un solo grupo con datos válidos.", call. = FALSE)
  f <- .elegir("¿Contra cuál grupo comparas? (la referencia, por ejemplo el control)", L)
  if (f == 0) .volver()
  L <- c(L[-f], L[f])
  datos <- paste0("datos <- na.omit(base[, ", .cols(c(v, g, if (n == 4) ti)), "])")
  if (n == 4) {
    co <- .cola_razon("HR", "el hazard", L[1], L[2])
    return(.hacer(paste0("Hazard ratio: ", nom, ", ", L[1], " contra ", L[2]),
      c(datos, paste0("datos$evento_1 <- as.integer(datos$", .nom(v), " == ", .txt(ev), ")"),
        paste0("datos$", .nom(g), " <- relevel(factor(datos$", .nom(g), "), ref = ", .txt(L[2]), ")"),
        paste0("modelo <- coxph(Surv(", .nom(ti), ", evento_1) ~ ", .nom(g), ", data = datos)"),
        "summary(modelo)   # el HR es exp(coef)",
        if (co != "dos") c("z <- summary(modelo)$coefficients[1, \"z\"]",
                           paste0("pnorm(z", if (co == "derecha") ", lower.tail = FALSE", ")   # valor p de una cola")),
        "cox.zph(modelo)   # supuesto de riesgos proporcionales"),
      hazard_ratio(b[[ti]], si, b[[g]], L[2], co, nom)))
  }
  co <- .cola_razon(c("RR", "OR")[n], c("el riesgo", "el odds")[n], L[1], L[2])
  gr <- factor(as.character(b[[g]][ok]), levels = L)
  casos <- as.vector(tapply(si[ok], gr, sum)); total <- as.vector(table(gr))
  .hacer(paste0(c("Risk ratio: ", "Odds ratio: ")[n], nom, ", ", L[1], " contra ", L[2]),
    c(datos, paste0("grupo <- factor(datos$", .nom(g), ", levels = ", .cols(L), ")   # el segundo es la referencia"),
      paste0("casos <- as.vector(tapply(datos$", .nom(v), " == ", .txt(ev), ", grupo, sum))"),
      "total <- as.vector(table(grupo))", .cod_razon(n, co)),
    (if (n == 1) riesgo_relativo else odds_ratio)(casos, total, L, co, nom))
}

.cod_razon <- function(k, co) {
  s <- c("RR", "OR")[k]; q <- if (co == "dos") "0.975" else "0.95"
  c(if (k == 1) c("riesgo <- casos / total", "riesgo", "RR <- riesgo[1] / riesgo[2]",
                  "ee <- sqrt(sum(1 / casos) - sum(1 / total))   # error estándar del logaritmo")
    else c("odds <- casos / (total - casos)", "odds", "OR <- odds[1] / odds[2]",
           "ee <- sqrt(sum(1 / casos) + sum(1 / (total - casos)))   # error estándar del logaritmo"),
    s, switch(co, dos = paste0("exp(log(", s, ") + c(-1, 1) * qnorm(0.975) * ee)   # IC 95%"),
              izquierda = paste0("exp(log(", s, ") + qnorm(0.95) * ee)   # límite superior, una cola"),
              derecha = paste0("exp(log(", s, ") - qnorm(0.95) * ee)   # límite inferior, una cola")),
    paste0("z <- log(", s, ") / ee"),
    switch(co, dos = "2 * pnorm(-abs(z))   # valor p, dos colas", izquierda = "pnorm(z)   # valor p, cola izquierda",
           derecha = "pnorm(z, lower.tail = FALSE)   # valor p, cola derecha"))
}

.menu_relacional <- function(b) {
  n <- .elegir("¿QUÉ RELACIÓN QUIERES VER?", c("Entre dos números (correlación de Pearson)",
                                   "Entre dos números, por orden (correlación de Spearman)",
                                   "Explicar un número con una o más variables (regresión)",
                                   "Lo mismo, pero por pasos (regresión jerárquica)",
                                   "Entre dos categorías (chi cuadrado)"))
  if (n == 0) .volver()
  if (n == 5) return(.cruce(b))
  tipo <- "numerica"
  if (n <= 2) {
    x <- .elegir_variable(b, tipo, "Primera variable:")
    y <- .elegir_variable(b, tipo, "Segunda variable:", sin = x)
    met <- if (n == 1) "pearson" else "spearman"
    return(.hacer(paste0("Correlación (", met, "): ", x, " y ", y),
                  paste0("cor.test(", .ref(x), ", ", .ref(y), ", method = \"", met, "\")"),
                  correlacion(b[[x]], b[[y]], met)))
  }
  y <- .elegir_variable(b, tipo, "¿Qué resultado quieres explicar?")
  x1 <- .elegir_varias(b, y, if (n == 3) "¿Con qué variables lo explicas?" else "PASO 1: ¿qué variables pones primero?")
  if (n == 3) return(.hacer(paste("Regresión lineal:", y),
                            c(paste0("modelo <- lm(", .fcod(.f(y, x1)), ", data = base)"),
                              "summary(modelo)", "confint(modelo)   # IC 95%"),
                            regresion(.f(y, x1), b)))
  x2 <- .elegir_varias(b, c(y, x1), "PASO 2: ¿qué variables agregas?")
  .hacer(paste("Regresión jerárquica:", y),
         c(paste0("datos <- na.omit(base[, ", .cols(c(y, x1, x2)), "])   # los mismos casos en los dos pasos"),
           paste0("paso1 <- lm(", .fcod(.f(y, x1)), ", data = datos)"),
           paste0("paso2 <- lm(", .fcod(.f(y, c(x1, x2))), ", data = datos)"),
           "summary(paso1)", "summary(paso2)", "anova(paso1, paso2)   # ¿aporta el paso 2?",
           "r1 <- summary(paso1)$r.squared", "r2 <- summary(paso2)$r.squared",
           "r2 - r1                # cambio en R cuadrado", "(r2 - r1) / (1 - r2)   # f cuadrado"),
         regresion_jerarquica(.f(y, x1), .f(y, c(x1, x2)), b))
}

.elegir_varias <- function(b, sin, pregunta) {
  v <- setdiff(names(b), sin)
  if (length(v) == 0) stop("No quedan variables para agregar.", call. = FALSE)
  repeat {
    cat("\n", pregunta, "\n", sep = ""); cat(paste0("  ", seq_along(v), ". ", .con_descripcion(b, v)), sep = "\n")
    cat("  0. Volver\n")
    r <- .leer("Escribe uno o más números separados por coma: ")
    n <- suppressWarnings(as.numeric(strsplit(r, "[, ]+")[[1]]))
    if (length(n) == 1 && !is.na(n) && n == 0) .volver()
    if (length(n) > 0 && all(n %in% seq_along(v))) {
      .sesion$usadas <- c(.sesion$usadas, v[n])
      return(v[unique(n)])
    }
    cat("No entendí. Por ejemplo: 1,3\n")
  }
}

.menu_graficos <- function(b) {
  n <- .elegir("¿QUÉ GRÁFICO?", c("Barras: porcentaje de cada categoría", "Torta: partes de un total",
                                  "Histograma: cómo se reparte un número", "Cajas: un número según grupos",
                                  "Nube de puntos: dos números", "Línea: un promedio a lo largo del tiempo"))
  if (n == 0) .volver()
  tipo <- if (n <= 2) "categorica" else "numerica"
  if (n <= 2) {
    v <- .elegir_variable(b, tipo, "¿Qué variable?"); ti <- paste0(", main = ", .txt(v), ")")
    if (n == 1) return(.hacer(paste("Gráfico de barras de", v),
      paste0("barplot(100 * prop.table(table(", .ref(v), ")), ylab = \"Porcentaje\"", ti), barras(b[[v]], titulo = v)))
    return(.hacer(paste("Gráfico de torta de", v), paste0("pie(table(", .ref(v), ")", ti), torta(b[[v]], titulo = v)))
  }
  n <- n - 2
  if (n == 1) {
    v <- .elegir_variable(b, tipo, "¿Qué variable?")
    return(.hacer(paste("Histograma de", v),
                  c(paste0("hist(", .ref(v), ", main = ", .txt(v), ", xlab = ", .txt(v), ", ylab = \"Casos\")"),
                    paste0("abline(v = mean(", .ref(v), ", na.rm = TRUE), lwd = 3)              # media"),
                    paste0("abline(v = median(", .ref(v), ", na.rm = TRUE), lwd = 3, lty = 2)   # mediana")),
                  histograma(b[[v]], titulo = v, eje = v)))
  }
  y <- .elegir_variable(b, tipo, "¿Qué resultado va en el eje vertical?")
  x <- switch(n - 1,
              .elegir_variable(b, "categorica", "¿Qué grupos quieres comparar? Por ejemplo, hombres y mujeres.", sin = y),
              .elegir_variable(b, tipo, "¿Qué va en el eje horizontal?", sin = y),
              .elegir_variable(b, "cualquiera", "¿Qué va en el eje horizontal? (año, mes, sesión...)", sin = y))
  fo <- .fcod(.f(y, x))
  if (n == 2) .hacer(paste("Cajas:", y, "según", x), paste0("boxplot(", fo, ", data = base)"), cajas(.f(y, x), b))
  else if (n == 3) .hacer(paste("Nube de puntos:", y, "y", x),
    c(paste0("plot(", fo, ", data = base)"), paste0("abline(lm(", fo, ", data = base))")), dispersion(.f(y, x), b))
  else .hacer(paste("Línea: promedio de", y, "según", x),
    c(paste0("promedios <- tapply(", .ref(y), ", ", .ref(x), ", mean, na.rm = TRUE)"),
      paste0("plot(seq_along(promedios), promedios, type = \"o\", xaxt = \"n\", xlab = ", .txt(x), ", ylab = ", .txt(y), ")"),
      "axis(1, at = seq_along(promedios), labels = names(promedios))"), linea(.f(y, x), b))
}

.leer_valor <- function(texto) {
  repeat {
    x <- gsub("[ $%]", "", .leer(texto))
    if (tolower(x) == "v") .volver()
    if (grepl("^-?[0-9]{1,3}([.][0-9]{3})+(,[0-9]+)?$", x)) x <- gsub(".", "", x, fixed = TRUE)   # 1.200.000
    n <- suppressWarnings(as.numeric(sub(",", ".", x)))
    if (!is.na(n)) return(n)
    cat("Escribe solo un número, o v para volver.\n")
  }
}

# Pide UNA condición. Devuelve qué casos la cumplen, su código y cómo se lee.
.pedir_condicion <- function(b, p1 = "¿Por qué variable quieres filtrar?", p2 = "¿Cuáles casos quieres MANTENER? Los que tienen", con_na = FALSE) {
  v <- .elegir_variable(b, "cualquiera", p1); x <- b[[v]]
  r <- paste0("base_completa$", .nom(v))
  if (is.numeric(x)) {
    cat("\n", v, " va de ", .corto(min(x, na.rm = TRUE)), " a ", .corto(max(x, na.rm = TRUE)), ".\n", sep = "")
    k <- .elegir(paste0(p2, " ", v, "..."),
                 c("mayor que un valor", "mayor o igual a un valor", "menor que un valor", "menor o igual a un valor",
                   "igual a un valor", "distinto de un valor", "entre dos valores (los incluye)"))
    if (k == 0) .volver()
    a <- .leer_valor(if (k == 7) "Desde: " else "Valor: ")
    n <- function(i) format(i, scientific = FALSE, trim = TRUE, digits = 15)
    if (k == 7) {
      z <- .leer_valor("Hasta: "); if (z < a) { t <- a; a <- z; z <- t }
      return(list(si = x >= a & x <= z, cod = paste0("(", r, " >= ", n(a), " & ", r, " <= ", n(z), ")"),
                  dice = paste(v, "entre", .corto(a), "y", .corto(z))))
    }
    op <- c(">", ">=", "<", "<=", "==", "!=")[k]
    return(list(si = do.call(op, list(x, a)), cod = paste(r, op, n(a)),
                dice = paste(v, c("mayor que", "mayor o igual a", "menor que", "menor o igual a", "igual a", "distinto de")[k], .corto(a))))
  }
  g <- levels(droplevels(factor(x)))
  if (length(g) > 40) stop("Esa variable tiene demasiados valores distintos para elegirlos en una lista.", call. = FALSE)
  repeat {
    cat("\n", p2, " ", v, "...\n", sep = ""); cat(paste0("  ", seq_along(g), ". ", g), sep = "\n"); cat("  0. Volver\n")
    n <- suppressWarnings(as.numeric(strsplit(.leer("Escribe uno o más números separados por coma: "), "[, ]+")[[1]]))
    if (length(n) == 1 && !is.na(n) && n == 0) .volver()
    if (length(n) > 0 && all(n %in% seq_along(g))) break
    cat("No entendí. Por ejemplo: 1,3\n")
  }
  e <- g[unique(n)]
  list(si = ifelse(is.na(x), NA, as.character(x) %in% e),
       cod = if (length(e) == 1) paste(r, "==", .txt(e))
             else if (con_na) paste0("(", paste(r, "==", .txt(e), collapse = " | "), ")")   # si falta el dato, queda NA
             else paste0(r, " %in% ", .cols(e)),
       dice = paste(v, "=", paste(e, collapse = " o ")))
}

# Arma el filtro completo, con condiciones encadenadas. Siempre parte de todos los casos.
.condiciones <- function(completa, p1, p2, crear = FALSE) {
  pedir <- function() .pedir_condicion(completa, p1, p2, crear)
  f <- pedir()
  repeat {
    k <- .elegir(paste0(if (crear) "Condición: " else "Vas a mantener: ", f$dice, "  (", sum(f$si, na.rm = TRUE), " de ", nrow(completa), " casos)\n¿Agrego otra condición?"),
                 c(if (crear) "No, así está bien" else "No, aplicar el filtro así", "Sí, con Y: tienen que cumplir las dos cosas", "Sí, con O: basta con que cumplan una"), "Cancelar")
    if (k == 0) .volver()
    if (k == 1) return(f)
    g <- tryCatch(pedir(), volver = function(e) NULL)
    if (is.null(g)) next
    y <- k == 2; op <- if (y) "&" else "|"
    p <- !is.null(f$op) && f$op != op   # paréntesis solo si se mezclan Y con O
    f <- list(si = if (y) f$si & g$si else f$si | g$si,
              cod = paste(if (p) paste0("(", f$cod, ")") else f$cod, op, g$cod),
              dice = paste(if (p) paste0("(", f$dice, ")") else f$dice, if (y) "Y" else "O", g$dice), op = op)
  }
}

.menu_filtro <- function(completa) {
  f <- .condiciones(completa, "¿Por qué variable quieres filtrar?", "¿Cuáles casos quieres MANTENER? Los que tienen")
  si <- which(f$si)
  if (length(si) == 0) stop("Ningún caso cumple eso, así que no filtré nada.", call. = FALSE)
  b <- droplevels(completa[si, , drop = FALSE]); rownames(b) <- NULL
  attr(b, "descripcion") <- attr(completa, "descripcion")
  .hacer(paste("Filtro. Se mantienen:", f$dice), paste0("base <- droplevels(base_completa[which(", f$cod, "), ])"), NULL)
  .sesion$filtro <- f$dice
  cat("\nListo: quedaron ", nrow(b), " de ", nrow(completa), " casos.\n", sep = "")
  sin <- sum(is.na(f$si)); if (sin > 0) cat("Entre los que salieron hay ", sin, " sin dato en alguna de esas variables.\n", sep = "")
  if (nrow(b) < 30) cat("Ojo: son menos de 30 casos. Los resultados serán poco estables.\n")
  b
}

.quitar_filtro <- function(completa) {
  .hacer("Quitar el filtro: vuelven todos los casos", "base <- base_completa", NULL); .sesion$filtro <- NULL
  cat("\nListo: trabajas otra vez con los ", nrow(completa), " casos.\n", sep = "")
  completa
}

.preguntar_filtro <- function(b, completa) {
  if (is.null(.sesion$filtro)) {
    k <- .elegir("¿DESEAS FILTRAR? (usar solo algunos casos)", c("No, usar todos", "Sí"))
    if (k == 0) .volver()
    return(if (k == 1) b else .menu_filtro(completa))
  }
  k <- .elegir(paste0("Tienes un filtro puesto: ", .sesion$filtro, ". ¿Qué hago?"),
               c("Dejarlo así", "Cambiarlo por otro", "Quitarlo y usar todos los casos"))
  if (k == 0) .volver()
  switch(k, b, .menu_filtro(completa), .quitar_filtro(completa))
}

# ---------- Agrupar: crear intervalos o juntar categorías ----------

# Cortes: desde qué valor empieza cada tramo nuevo. c(30, 45) da: menos de 30, 30 a 44, 45 o más.
.etiquetas_tramos <- function(cortes, entero) {
  k <- length(cortes); f <- vapply(cortes, .corto, "")
  entero <- entero && all(cortes == round(cortes))
  medio <- if (k > 1) vapply(seq_len(k - 1), function(i) {
    if (!entero) return(paste(f[i], "a menos de", f[i + 1]))
    if (cortes[i + 1] - cortes[i] == 1) f[i] else paste(f[i], "a", .corto(cortes[i + 1] - 1))
  }, "") else character(0)
  c(paste("Menos de", f[1]), medio, paste(f[k], "o más"))
}

agrupar <- function(x, cortes) {
  .numerica(x); cortes <- sort(unique(cortes))
  droplevels(cut(x, c(-Inf, cortes, Inf), right = FALSE,
                 labels = .etiquetas_tramos(cortes, all(x == round(x), na.rm = TRUE))))
}

.leer_cortes <- function(texto = "Cortes, separados por un espacio, por ejemplo 30 45 (o v para volver): ") {
  repeat {
    x <- .leer(texto)
    if (tolower(x) == "v") .volver()
    p <- if (grepl("[; ]", x)) strsplit(gsub(",(?=[; ])", "", x, perl = TRUE), "[; ]+")[[1]] else strsplit(x, ",")[[1]]
    p <- gsub("[$%]", "", p); mil <- grepl("^-?[0-9]{1,3}([.][0-9]{3})+(,[0-9]+)?$", p)
    p[mil] <- gsub(".", "", p[mil], fixed = TRUE)
    n <- suppressWarnings(as.numeric(sub(",", ".", p)))
    if (length(n) > 0 && !anyNA(n)) return(sort(unique(n)))
    cat("No entendí. Escribe solo números separados por un espacio.\n")
  }
}

.nombre_nuevo <- function(b, sugerido) {
  libre <- function(n) { m <- n; i <- 2; while (m %in% names(b)) { m <- paste0(n, "_", i); i <- i + 1 }; m }
  sugerido <- libre(sugerido)
  n <- gsub("[^[:alnum:]_.]+", "_", .leer(paste0("Nombre de la variable nueva (Enter para llamarla ", sugerido, "): ")))
  if (n == "") return(sugerido)
  if (grepl("^[^[:alpha:]]", n)) n <- paste0("v_", n)
  m <- libre(n); if (m != n) cat("Ese nombre ya existe, así que la llamé ", m, ".\n", sep = "")
  m
}

.tramos <- function(base, completa) {
  v <- .elegir_variable(completa, "numerica", "¿Qué número quieres separar en intervalos?"); x <- completa[[v]]
  z <- x[!is.na(x)]; if (length(unique(z)) < 3) stop("Esa variable tiene muy pocos valores distintos para agruparla.", call. = FALSE)
  entero <- all(z == round(z))
  cat("\n", v, " va de ", .corto(min(z)), " a ", .corto(max(z)), ". La mediana es ", .corto(median(z)), ".\n", sep = "")
  k <- .elegir("¿CÓMO ARMO LOS INTERVALOS?",
               c("Yo digo los cortes. Por ejemplo, 30 y 45: menos de 30, 30 a 44, 45 o más",
                 "Todos del mismo ancho. Por ejemplo, de 10 en 10",
                 "Grupos con una cantidad parecida de casos. Por ejemplo, 4 grupos (cuartiles)"))
  if (k == 0) .volver()
  if (k == 1) {
    cat("Escribe desde qué valor empieza cada tramo nuevo.\n"); cortes <- .leer_cortes()
  } else if (k == 2) {
    a <- .leer_valor("¿De cuánto en cuánto? "); if (a <= 0) stop("El ancho tiene que ser mayor que cero.", call. = FALSE)
    if ((max(z) - min(z)) / a > 30) stop("Saldrían más de 30 intervalos. Usa un ancho mayor.", call. = FALSE)
    cortes <- round(seq(floor(min(z) / a) * a, max(z) + a, by = a), 10)
  } else {
    q <- .leer_valor("¿Cuántos grupos? (de 2 a 10) ")
    if (!q %in% 2:10) stop("Tienen que ser entre 2 y 10 grupos.", call. = FALSE)
    cortes <- unname(quantile(base[[v]], seq_len(q - 1) / q, na.rm = TRUE))   # sobre los casos en uso
    cortes <- if (entero) ceiling(cortes) else if (diff(range(z)) > 1) round(cortes, 2) else signif(cortes, 6)
  }
  cortes <- sort(unique(cortes))
  if (k != 2) cortes <- cortes[cortes > min(z) & cortes <= max(z)]
  if (length(cortes) == 0) stop("Con esos cortes todos quedan en el mismo grupo.", call. = FALSE)
  if (k == 3 && length(cortes) < q - 1) cat("Hay muchos valores repetidos, así que salieron menos grupos: ", length(cortes) + 1, ".\n", sep = "")
  e <- .etiquetas_tramos(cortes, entero); br <- c(-Inf, cortes, Inf)
  hay <- table(cut(z, br, right = FALSE, labels = FALSE))   # en "mismo ancho", saca las puntas vacías
  r <- range(as.numeric(names(hay)))
  br <- br[r[1]:(r[2] + 1)]; e <- e[r[1]:r[2]]
  if (length(e) < 2) stop("Con ese ancho todos quedan en el mismo grupo. Usa uno menor.", call. = FALSE)
  nom <- .nombre_nuevo(completa, paste0(v, "_tramos"))
  num <- vapply(br, function(i) format(i, scientific = FALSE, trim = TRUE, digits = 15), "")
  list(nombre = nom, titulo = paste0("Agrupar ", v, " en intervalos: ", nom), numero = TRUE,
       cod = paste0("BASE$", .nom(nom), " <- droplevels(cut(BASE$", .nom(v), ", breaks = c(", paste(num, collapse = ", "),
                    "), right = FALSE, labels = ", .cols(e), "))"),
       f = function(b) droplevels(cut(b[[v]], br, right = FALSE, labels = e)))
}

.juntar <- function(completa) {
  v <- .elegir_variable(completa, "categorica", "¿De qué variable quieres juntar categorías?", grupos = c(3, 40))
  g <- levels(droplevels(factor(completa[[v]]))); destino <- setNames(g, g)
  repeat {
    cat("\n¿Cuáles quieres JUNTAR en una sola?\n")
    cat(paste0("  ", seq_along(g), ". ", g, ifelse(destino != g, paste0("  -> ", destino), "")), sep = "\n"); cat("  0. Volver\n")
    n <- suppressWarnings(as.numeric(strsplit(.leer("Escribe dos o más números separados por coma: "), "[, ]+")[[1]]))
    if (length(n) == 1 && !is.na(n) && n == 0) .volver()
    if (length(unique(n)) < 2 || !all(n %in% seq_along(g))) { cat("No entendí. Por ejemplo: 1,3\n"); next }
    repeat { nn <- .leer("¿Cómo se llama el grupo nuevo? "); if (nn != "") break }
    destino[unique(n)] <- nn
    if (length(unique(destino)) < 2) { cat("Así todos quedan en un solo grupo. Empieza de nuevo.\n"); destino[] <- g; next }
    s <- .elegir(paste0("Va quedando: ", paste(unique(destino), collapse = " / "), ". ¿Junto otras?"), c("No, así está bien", "Sí, juntar otras"))
    if (s == 0) .volver()
    if (s == 1) break
  }
  nom <- .nombre_nuevo(completa, paste0(v, "_agrupada")); niv <- unique(unname(destino)); a <- paste0("BASE$", .nom(nom))
  camb <- Filter(function(d) !identical(g[destino == d], d), niv)
  list(nombre = nom, titulo = paste0("Juntar categorías de ", v, ": ", nom), numero = FALSE,
       cod = c(paste0(a, " <- as.character(BASE$", .nom(v), ")"),
               vapply(camb, function(d) paste0(a, "[BASE$", .nom(v), " %in% ", .cols(g[destino == d]), "] <- ", .txt(d)), "", USE.NAMES = FALSE),
               paste0(a, " <- droplevels(factor(", a, ", levels = ", .cols(niv), "))")),
       f = function(b) droplevels(factor(unname(destino[as.character(b[[v]])]), levels = niv)))
}

.copia <- "   # también en la copia completa"

.menu_agrupar <- function(base, completa) {
  k <- .elegir("¿QUÉ QUIERES AGRUPAR?", c("Un número en intervalos. Por ejemplo, edad en tramos",
                                          "Categorías: juntar varias en una. Por ejemplo, Norte y Centro"))
  if (k == 0) .volver()
  v <- if (k == 1) .tramos(base, completa) else .juntar(completa)
  base[[v$nombre]] <- v$f(base); completa[[v$nombre]] <- v$f(completa)
  .hacer(v$titulo, c(gsub("BASE$", "base$", v$cod, fixed = TRUE),
                     paste0(gsub("BASE$", "base_completa$", v$cod, fixed = TRUE), .copia),
                     paste0("table(", .ref(v$nombre), ", useNA = \"ifany\")")), NULL)
  x <- base[[v$nombre]]; t <- table(x)
  cat("\nListo: creé la variable ", v$nombre, ". La original no cambió.\n\n", sep = "")
  print(data.frame(grupo = names(t), casos = as.vector(t), porcentaje = .pct(as.vector(t) / sum(t))), row.names = FALSE)
  if (anyNA(x)) cat("Sin dato: ", sum(is.na(x)), "\n", sep = "")
  if (min(t) < 5) cat("Ojo: hay grupos con menos de 5 casos. Conviene juntarlos con otro.\n")
  if (v$numero) .linea("Aparece con ese nombre en las listas de variables. Sirve para describir y hacer gráficos; para pruebas de hipótesis ",
                       "suele ser mejor el número original, porque al agrupar se pierde información.")
  else cat("Aparece con ese nombre en las listas de variables.\n")
  list(base = base, completa = completa)
}

# ---------- Corregir datos: NA, nombres, tipos, un dato puntual, repetidas ----------
# Todo se hace sobre la base en R. El archivo original nunca se toca.

.clave <- function(x) {   # "MUJER ", "mujer" y "Mujer" dan la misma clave
  x <- tolower(gsub("[[:space:]\u00a0]+", " ", x)); x <- gsub("^ | $", "", x)
  chartr("\u00e1\u00e9\u00ed\u00f3\u00fa\u00fc\u00f1", "aeiouun", x)
}
.cita <- function(x) ifelse(x == "", "(vacío)", paste0("\"", x, "\""))
.ncod <- function(i) vapply(i, function(k) format(k, scientific = FALSE, trim = TRUE, digits = 15), "", USE.NAMES = FALSE)
.confirma <- function(texto) if (.elegir(texto, c("Sí, hazlo", "No, déjalo como estaba")) != 1) .volver()
.varios <- function(pregunta, op) {
  repeat {
    cat("\n", pregunta, "\n", sep = ""); cat(paste0("  ", seq_along(op), ". ", op), sep = "\n"); cat("  0. Volver\n")
    n <- suppressWarnings(as.numeric(strsplit(.leer("Escribe uno o más números separados por coma: "), "[, ]+")[[1]]))
    if (length(n) == 1 && !is.na(n) && n == 0) .volver()
    if (length(n) > 0 && all(n %in% seq_along(op))) return(unique(n))
    cat("No entendí. Por ejemplo: 1,3\n")
  }
}
.conteo <- function(x) { t <- table(as.character(x)); setNames(as.vector(t), names(t)) }
.lista_corta <- function(x, max) {
  t <- .conteo(x); if (length(t) == 0) stop("Esa variable no tiene datos.", call. = FALSE)
  if (length(t) > max) stop("Esa variable tiene ", length(t), " valores distintos: son demasiados para una lista.", call. = FALSE)
  t
}

# Cada corrección devuelve: base nueva, título, código y mensaje
# Variable -> qué valores -> reemplazar por. Sirve para nombres, números y NA.
.un_reemplazo <- function(b, v) {
  x <- b[[v]]; r <- .ref(v); num <- is.numeric(x)
  if (num) {
    z <- x[!is.na(x)]
    if (length(z) > 0) cat("\n", v, " va de ", .corto(min(z)), " a ", .corto(max(z)), ". Sin dato: ", sum(is.na(x)), ".\n", sep = "")
    k <- .elegir(paste0("¿QUÉ VALORES DE ", v, " QUIERES REEMPLAZAR?"),
                 c("Todos los IGUALES a", "Todos los DISTINTOS de", "Todos los MENORES que", "Todos los MENORES O IGUALES a",
                   "Todos los MAYORES que", "Todos los MAYORES O IGUALES a", "Todos los que están ENTRE dos valores (los incluye)", "Los que están sin dato (NA)"))
    if (k == 0) .volver()
    if (k <= 2) {
      a <- .leer_cortes("¿Qué valor? Si son varios, sepáralos con un espacio (o v para volver): ")
      si <- x %in% a; if (k == 2) si <- !si & !is.na(x)
      cond <- if (length(a) == 1) paste(r, if (k == 1) "==" else "!=", .ncod(a))
              else paste0(if (k == 2) "!", r, " %in% c(", paste(.ncod(a), collapse = ", "), ")", if (k == 2) paste0(" & !is.na(", r, ")"))
      que <- paste(c("iguales a", "distintos de")[k], paste(.corto1(a), collapse = " o "))
    } else if (k <= 6) {
      op <- c("<", "<=", ">", ">=")[k - 2]; a <- .leer_valor("¿Qué valor? "); si <- do.call(op, list(x, a)); cond <- paste(r, op, .ncod(a))
      que <- paste(c("menores que", "menores o iguales a", "mayores que", "mayores o iguales a")[k - 2], .corto(a))
    } else if (k == 7) {
      a <- sort(c(.leer_valor("Desde: "), .leer_valor("Hasta: "))); si <- x >= a[1] & x <= a[2]
      cond <- paste0(r, " >= ", .ncod(a[1]), " & ", r, " <= ", .ncod(a[2])); que <- paste("entre", .corto(a[1]), "y", .corto(a[2]))
    }
    sin <- k == 8
  } else {
    k <- .elegir(paste0("¿QUÉ VALORES DE ", v, " QUIERES REEMPLAZAR?"),
                 c("Todos los IGUALES a", "Todos los DISTINTOS de", "Los que están sin dato (NA)"))
    if (k == 0) .volver()
    sin <- k == 3
    if (!sin) {
      t <- .conteo(x)
      a <- if (length(t) <= 60) names(t)[.varios("Elige el valor", paste0(.cita(names(t)), "  (", t, if (length(t)) " casos)"))]
           else .leer("Escribe el valor tal como aparece: ")
      si <- as.character(x) %in% a; if (k == 2) si <- !si & !is.na(x)
      cond <- if (length(a) == 1) paste(r, if (k == 1) "==" else "!=", .txt(a))
              else paste0(if (k == 2) "!", r, " %in% ", .cols(a), if (k == 2) paste0(" & !is.na(", r, ")"))
      que <- paste(c("iguales a", "distintos de")[k], paste(.cita(a), collapse = " o "))
    }
  }
  if (sin) { si <- is.na(x); cond <- paste0("is.na(", r, ")"); que <- "sin dato" }
  si <- which(si); if (length(si) == 0) stop("Ningún caso cumple eso, así que no cambié nada.", call. = FALSE)
  repeat { n <- .leer("REEMPLAZAR POR (escribe NA para dejarlo sin dato, o v para volver): "); if (n != "") break }
  if (tolower(n) == "v") .volver()
  cod <- character(0); na <- n == "NA"
  if (na && sin) stop("Esos casos ya están sin dato.", call. = FALSE)
  nn <- if (num && !na) .a_numero(n) else NA
  aviso <- if (sin) "\nOjo: vas a inventar un dato que falta. Hazlo solo si sabes con seguridad cuál es." else ""
  if (num && !na && is.na(nn)) aviso <- paste0(aviso, "\nOjo: ", .cita(n), " no es un número, así que ", v, " pasará a ser una categoría.")
  .confirma(paste0("En ", v, " voy a cambiar ", length(si), if (length(si) == 1) " caso" else " casos", ". Los ", if (sin) "que están ", que, " quedan como ", if (na) "NA" else if (num && !is.na(nn)) .corto(nn) else .cita(n), ".", aviso, "\n¿Está bien?"))
  if (na) { x[si] <- NA; val <- "NA" }
  else if (num && !is.na(nn)) { x[si] <- nn; val <- .ncod(nn) }
  else {
    val <- .txt(n)
    if (is.factor(x)) { if (!n %in% levels(x)) { cod <- paste0("levels(", r, ") <- c(levels(", r, "), ", val, ")"); levels(x) <- c(levels(x), n) } }
    x <- if (num || is.logical(x)) as.character(x) else x
    x[si] <- n
  }
  cod <- c(cod, paste0(r, "[which(", cond, ")] <- ", val))
  if (is.factor(x)) { x <- droplevels(x); cod <- c(cod, paste0(r, " <- droplevels(", r, ")")) }
  b[[v]] <- x
  list(b = b, cod = cod, dice = paste0(que, " por ", if (na) "NA" else n), n = length(si))
}
.corto1 <- function(a) vapply(a, .corto, "")
.a_numero <- function(n) {
  if (grepl("^-?[0-9]{1,3}([.][0-9]{3})+(,[0-9]+)?$", n)) n <- gsub(".", "", n, fixed = TRUE)
  suppressWarnings(as.numeric(sub(",", ".", n, fixed = TRUE)))
}

.corr_reemplazar <- function(b) {
  v <- .elegir_variable(b, "cualquiera", "¿En qué VARIABLE quieres reemplazar?"); cod <- dice <- character(0); tot <- 0
  repeat {
    h <- tryCatch(.un_reemplazo(b, v), volver = function(e) "salir",
                  error = function(e) { cat("\nNo se pudo: ", conditionMessage(e), "\n", sep = ""); NULL })
    if (identical(h, "salir")) { if (tot == 0) .volver(); break }
    if (!is.null(h)) {
      b <- h$b; cod <- c(cod, h$cod); dice <- c(dice, h$dice); tot <- tot + h$n
      cat("\nHecho: ", h$n, if (h$n == 1) " caso cambiado.\n" else " casos cambiados.\n", sep = ""); .como_quedo(b[[v]])
    }
    if (.elegir(paste0("¿Otro reemplazo en ", v, "?"), c("No, terminé", "Sí")) != 2) break
  }
  if (tot == 0) .volver()
  list(b = b, titulo = paste0("Reemplazar en ", v, ": ", paste(dice, collapse = "; ")), cod = cod, dice = paste0("Los cambios en ", v, " quedaron anotados en tu sintaxis."))
}
.como_quedo <- function(x) {
  if (is.numeric(x) && length(unique(x)) > 15) {
    z <- x[!is.na(x)]; if (length(z)) cat("Ahora va de ", .corto(min(z)), " a ", .corto(max(z)), ". Sin dato: ", sum(is.na(x)), ".\n", sep = "")
  } else {
    t <- .conteo(x); if (length(t) > 40) return(invisible())
    print(data.frame(valor = c(names(t), if (anyNA(x)) "sin dato (NA)"), casos = c(unname(t), if (anyNA(x)) sum(is.na(x)))), row.names = FALSE)
  }
}

.corr_nombres <- function(b) {
  v <- .elegir_variable(b, "cualquiera", "¿En qué variable quieres arreglar los nombres?"); x <- b[[v]]; r <- .ref(v); fa <- is.factor(x)
  t <- .lista_corta(x, 60); g <- names(t); destino <- setNames(g, g)
  clave <- .clave(g)
  for (cl in unique(clave[duplicated(clave)])) {
    if (cl == "") next
    i <- which(clave == cl); mejor <- trimws(gsub("[[:space:]\u00a0]+", " ", g[i][which.max(t[i])]))
    k <- .elegir(paste0("Estos parecen ser lo mismo: ", paste0(.cita(g[i]), " (", t[i], ")", collapse = ", "), ". ¿Los uno?"),
                 c(paste0("Sí, todos como ", .cita(mejor)), "Sí, pero con otro nombre", "No, son distintos"), "Cancelar")
    if (k == 0) .volver()
    if (k == 2) repeat { mejor <- .leer("¿Qué nombre les pongo? "); if (mejor != "") break }
    if (k <= 2) destino[i] <- mejor
  }
  repeat {
    k <- .elegir(paste0("Los nombres van quedando así: ", paste(.cita(unique(destino)), collapse = ", "), ". ¿Cambio algún otro?"),
                 c("No, así está bien", "Sí, cambiar otro. Por ejemplo, M por Mujer, o 1 por Hombre"), "Cancelar")
    if (k == 0) .volver()
    if (k == 1) break
    u <- unique(unname(destino)); n <- .varios("¿Cuáles cambio?", .cita(u))
    repeat { nn <- .leer("¿Qué nombre les pongo? "); if (nn != "") break }
    destino[destino %in% u[n]] <- nn
  }
  camb <- unique(unname(destino[destino != g]))
  if (length(camb) == 0) stop("No había nada que cambiar.", call. = FALSE)
  cod <- character(0)
  if (is.numeric(x) || is.logical(x)) cod <- paste0(r, " <- as.character(", r, ")")
  s <- if (fa) paste0("levels(", r, ")") else r
  cod <- c(cod, vapply(camb, function(d) paste0(s, "[", s, " %in% ", .cols(g[destino == d]), "] <- ", .txt(d)), "", USE.NAMES = FALSE))
  nuevo <- unname(destino[as.character(x)])
  if (fa) { l <- levels(x); l2 <- ifelse(l %in% g, destino[l], l); nuevo <- x; levels(nuevo) <- unname(l2) }
  antes <- length(g); b[[v]] <- nuevo
  list(b = b, titulo = paste("Homogeneizar nombres de", v), cod = c(cod, paste0("table(", r, ", useNA = \"ifany\")")),
       dice = paste0(v, " pasó de ", antes, " a ", length(unique(destino)), " categorías."), tabla = nuevo)
}

.corr_tipo <- function(b) {
  v <- .elegir_variable(b, "cualquiera", "¿A qué variable le cambio el tipo?"); x <- b[[v]]; r <- .ref(v)
  if (is.numeric(x)) {
    .confirma(paste0(v, " está como número. ¿La paso a categoría?"))
    b[[v]] <- factor(x)
    return(list(b = b, titulo = paste("Pasar", v, "a categoría"), cod = paste0(r, " <- factor(", r, ")"), dice = paste0(v, " ahora es una categoría.")))
  }
  z <- trimws(as.character(x)); z[z == ""] <- NA; con <- z[!is.na(z)]
  mil <- "^-?[0-9]{1,3}([.][0-9]{3})+$"; coma <- any(grepl(",[0-9]+$", con))
  puntos <- grepl(".", con, fixed = TRUE) & grepl("^-?[0-9.]+$", con)
  quita <- coma || (any(puntos) && all(grepl(mil, con[puntos])))
  if (quita && !coma) {
    k <- .elegir(paste0("Hay números como ", con[puntos][1], ". ¿Qué es el punto?"), c("Separador de miles (1.200 es mil doscientos)", "Decimal (1.200 es uno coma dos)"))
    if (k == 0) .volver()
    quita <- k == 1
  }
  w <- z; if (quita) w <- gsub(".", "", w, fixed = TRUE); w <- sub(",", ".", w, fixed = TRUE)
  n <- suppressWarnings(as.numeric(w)); malos <- unique(z[!is.na(z) & is.na(n)])
  if (all(is.na(n))) stop("Ninguno de esos valores es un número. Déjala como categoría.", call. = FALSE)
  if (length(malos) > 0) cat("\nEstos no son números y quedarían como NA: ", paste(.cita(head(malos, 10)), collapse = ", "), if (length(malos) > 10) " y otros", ".\n", sep = "")
  .confirma(paste0("Voy a pasar ", v, " a número. ¿Está bien?"))
  b[[v]] <- n; e <- paste0("trimws(as.character(", r, "))")
  if (quita) e <- paste0("gsub(\".\", \"\", ", e, ", fixed = TRUE)")
  list(b = b, titulo = paste("Pasar", v, "a número"), cod = paste0(r, " <- suppressWarnings(as.numeric(sub(\",\", \".\", ", e, ", fixed = TRUE)))"),
       dice = paste0(v, " ahora es número: va de ", .corto(min(n, na.rm = TRUE)), " a ", .corto(max(n, na.rm = TRUE)), ", con ", sum(is.na(n)), " datos perdidos."))
}

.corr_uno <- function(b) {
  k <- .elegir("¿Cómo encuentro a la persona?", c("Por su ID u otra variable", "Por el número de fila en la planilla"))
  if (k == 0) .volver()
  if (k == 2) {
    i <- .leer_numero("Número de fila: "); if (!i %in% seq_len(nrow(b))) stop("Esa fila no existe.", call. = FALSE)
    donde <- .ncod(i); quien <- paste("fila", i)
  } else {
    id <- .elegir_variable(b, "cualquiera", "¿Con qué variable la busco?"); a <- .leer(paste0("¿Qué valor tiene en ", id, "? "))
    i <- which(if (is.numeric(b[[id]])) b[[id]] == suppressWarnings(as.numeric(sub(",", ".", a))) else as.character(b[[id]]) == a)
    if (length(i) == 0) stop("No encontré a nadie con ese valor.", call. = FALSE)
    if (length(i) > 1) stop("Hay ", length(i), " casos con ese valor (filas ", paste(head(i, 10), collapse = ", "), "). Búscala por número de fila.", call. = FALSE)
    donde <- paste0("which(", .ref(id), " == ", if (is.numeric(b[[id]])) .ncod(b[[id]][i]) else .txt(a), ")"); quien <- paste(id, "=", a)
  }
  cat("\nEste es el caso:\n"); print(as.data.frame(t(vapply(b[i, , drop = FALSE], as.character, ""))), row.names = FALSE)
  v <- .elegir_variable(b, "cualquiera", "¿Qué dato le corrijo?"); x <- b[[v]]; r <- .ref(v); viejo <- as.character(x[i])
  n <- .leer(paste0("Ahora dice ", if (is.na(viejo)) "NA" else viejo, ". ¿Qué debe decir? (escribe NA si no se sabe): "))
  if (n == "") .volver()
  cod <- character(0)
  if (toupper(n) == "NA") { n <- NA; val <- "NA" }
  else if (is.numeric(x)) {
    n <- suppressWarnings(as.numeric(sub(",", ".", if (grepl("^-?[0-9]{1,3}([.][0-9]{3})+(,[0-9]+)?$", n)) gsub(".", "", n, fixed = TRUE) else n)))
    if (is.na(n)) stop(v, " es un número, así que el dato nuevo también tiene que serlo.", call. = FALSE)
    val <- .ncod(n)
  } else {
    val <- .txt(n)
    if (!n %in% as.character(x)) .confirma(paste0(.cita(n), " no existe todavía en ", v, ". ¿Lo agrego como una categoría nueva?"))
    if (is.factor(x) && !n %in% levels(x)) { cod <- paste0("levels(", r, ") <- c(levels(", r, "), ", val, ")"); levels(x) <- c(levels(x), n) }
  }
  x[i] <- n; b[[v]] <- x
  list(b = b, titulo = paste0("Corregir un dato: ", v, " en ", quien), cod = c(cod, paste0(r, "[", donde, "] <- ", val)),
       dice = paste0(v, " pasó de ", if (is.na(viejo)) "NA" else viejo, " a ", if (is.na(n)) "NA" else if (is.numeric(n)) .corto(n) else n, "."))
}

.corr_repetidas <- function(b) {
  k <- .elegir("¿Qué repetidos busco?", c("Filas idénticas en todo", "Mismo ID, aunque cambie algún otro dato"))
  if (k == 0) .volver()
  if (k == 1) { d <- duplicated(b); cod <- "base <- base[!duplicated(base), ]"; que <- "filas idénticas" }
  else { id <- .elegir_variable(b, "cualquiera", "¿Cuál es el ID?"); x <- b[[id]]; d <- duplicated(x) & !is.na(x)
         cod <- paste0("base <- base[!(duplicated(", .ref(id), ") & !is.na(", .ref(id), ")), ]"); que <- paste("casos con el mismo", id) }
  if (!any(d)) stop("No hay ", que, ". No cambié nada.", call. = FALSE)
  todas <- if (k == 1) d | duplicated(b, fromLast = TRUE) else x %in% x[d]
  cat("\nEstos son los repetidos (el primer número es la fila):\n"); m <- b[todas, , drop = FALSE]
  if (k == 2) m <- m[order(m[[id]]), , drop = FALSE]
  print(head(m, 20))
  .confirma(paste0("Voy a borrar ", sum(d), " y dejar el primero de cada uno", if (k == 2) ". Si los datos son distintos, revisa antes cuál es el correcto", ". ¿Está bien?"))
  a <- attr(b, "descripcion"); b <- b[!d, , drop = FALSE]; rownames(b) <- NULL; attr(b, "descripcion") <- a
  list(b = b, titulo = paste("Quitar", que), cod = c(cod, "rownames(base) <- NULL"), dice = paste0("Quedaron ", nrow(b), " filas."))
}

.corr_variable <- function(b) {
  v <- .elegir_variable(b, "cualquiera", "¿A qué variable le cambio el nombre?"); n <- .nombre_nuevo(b, paste0(v, "_nueva"))
  d <- attr(b, "descripcion"); if (!is.null(d)) names(d)[names(d) == v] <- n
  names(b)[names(b) == v] <- n; attr(b, "descripcion") <- d
  list(b = b, titulo = paste("Cambiar el nombre de", v, "por", n), cod = paste0("names(base)[names(base) == ", .txt(v), "] <- ", .txt(n)), dice = paste0(v, " ahora se llama ", n, "."))
}

.guardar_base <- function(b) {
  f <- paste0("base_corregida_", format(Sys.time(), "%Y-%m-%d_%H%M%S"), ".csv"); con <- file(f, open = "wb"); on.exit(close(con))
  writeBin(as.raw(c(0xef, 0xbb, 0xbf)), con)   # para que Excel muestre bien las tildes
  writeLines(enc2utf8(utils::capture.output(utils::write.csv2(b, row.names = FALSE, na = ""))), con, useBytes = TRUE)
  cat("\nListo: guardé la base corregida en\n ", normalizePath(f, winslash = "/"), "\nEs un archivo nuevo. El original sigue igual.\n")
}

.menu_corregir <- function(base, completa) {
  k <- .elegir("¿QUÉ QUIERES CORREGIR? (tu archivo original no se toca)",
    c("Reemplazar: eliges variable, valor y por cuál cambiarlo (también por NA)",
      "Homogeneizar nombres: busca solo los repetidos, como mujer, MUJER y \"Mujer \"",
      "Cambiar el tipo: de texto a número, o de número a categoría",
      "Corregir el dato de una persona", "Quitar repetidos", "Cambiar el nombre de una variable",
      "Guardar la base corregida en un archivo nuevo"))
  if (k == 0) .volver()
  if (k == 7) { .guardar_base(completa); return(list(base = base, completa = completa)) }
  if (!is.null(.sesion$filtro)) cat("\nLas correcciones se hacen sobre todos los casos, así que al terminar quito el filtro.\n")
  h <- list(.corr_reemplazar, .corr_nombres, .corr_tipo, .corr_uno, .corr_repetidas, .corr_variable)[[k]](completa)
  if (!is.null(.sesion$filtro)) .quitar_filtro(completa)
  .hacer(h$titulo, c(h$cod, paste0("base_completa <- base", .copia)), NULL)
  cat("\nListo. ", h$dice, "\n", sep = "")
  if (!is.null(h$tabla)) { t <- .conteo(h$tabla); print(data.frame(categoria = names(t), casos = unname(t)), row.names = FALSE) }
  list(base = h$b, completa = h$b)
}

# ---------- Crear una variable nueva ----------
# Arma el código con BASE$; el mismo código se aplica a la base en uso y a la copia completa.
.menu_nueva <- function(base, completa) {
  k <- .elegir("¿CÓMO ES LA VARIABLE NUEVA?",
    c("Una cuenta entre dos variables. Por ejemplo, cambio = estrés después - estrés antes",
      "Una cuenta con un número fijo. Por ejemplo, ingresos dividido por 1000",
      "Sumar o promediar varias preguntas. Por ejemplo, el puntaje de una escala",
      "Sí o No según una condición. Por ejemplo, mayor de 40 años",
      "Invertir una pregunta de escala, para que 1 pase a ser 5 y 5 pase a ser 1"))
  if (k == 0) .volver()
  R <- function(v) paste0("BASE$", .nom(v)); ops <- c("-", "+", "/", "*"); extra <- character(0)
  if (k == 1) {
    a <- .elegir_variable(completa, "numerica", "Primera variable:")
    z <- .elegir_variable(completa, "numerica", "Segunda variable:", sin = a)
    o <- .elegir("¿Qué cuenta hago?", paste(a, c("menos", "más", "dividido por", "multiplicado por"), z)); if (o == 0) .volver()
    e <- paste(R(a), ops[o], R(z)); sug <- c("cambio", "suma", "razon", "producto")[o]; div <- o == 3
    que <- paste(a, ops[o], z)
  } else if (k == 2) {
    a <- .elegir_variable(completa, "numerica", "¿Qué variable?")
    o <- .elegir("¿Qué cuenta hago?", paste(a, c("menos", "más", "dividido por", "multiplicado por"), "un número")); if (o == 0) .volver()
    n <- .leer_valor("¿Qué número? "); if (o == 3 && n == 0) stop("No se puede dividir por cero.", call. = FALSE)
    e <- paste(R(a), ops[o], if (n < 0) paste0("(", .ncod(n), ")") else .ncod(n)); sug <- paste0(a, "_nueva"); div <- FALSE
    que <- paste(a, ops[o], .corto(n))
  } else if (k == 3) {
    v <- .elegir_varias(completa[vapply(completa, is.numeric, TRUE)], character(0), "¿Qué preguntas junto? (solo aparecen las numéricas)")
    if (length(v) < 2) stop("Elige al menos dos.", call. = FALSE)
    o <- .elegir("¿Qué hago con ellas?", c("Sumarlas (solo quienes respondieron todas)", "Promediarlas (solo quienes respondieron todas)",
                                         "Promediar las que cada persona respondió, aunque le falten algunas")); if (o == 0) .volver()
    e <- paste0(if (o == 1) "rowSums" else "rowMeans", "(BASE[, ", .cols(v), "]", if (o == 3) ", na.rm = TRUE", ")")
    sug <- "puntaje"; div <- o == 3; que <- paste(if (o == 1) "suma de" else "promedio de", paste(v, collapse = ", "))
    r <- vapply(completa[v], function(x) diff(range(x, na.rm = TRUE)), 0)
    if (max(r) > 2 * min(r)) .linea("Ojo: esas variables no usan la misma escala. Sumarlas o promediarlas puede no tener sentido.")
  } else if (k == 4) {
    f <- .condiciones(completa, "¿De qué variable depende?", "¿Quiénes cumplen la condición? Los que tienen", TRUE)
    si <- .leer("¿Cómo se llama a quienes la cumplen? (Enter para Sí): "); if (si == "") si <- "Sí"
    no <- .leer("¿Y a quienes no la cumplen? (Enter para No): "); if (no == "") no <- "No"
    if (si == no) stop("Los dos nombres tienen que ser distintos.", call. = FALSE)
    e <- paste0("factor(ifelse(", gsub("base_completa$", "BASE$", f$cod, fixed = TRUE), ", ", .txt(si), ", ", .txt(no), "), levels = ", .cols(c(si, no)), ")")
    sug <- "condicion"; div <- FALSE; que <- paste0(si, " si ", f$dice)
  } else {
    a <- .elegir_variable(completa, "numerica", "¿Qué pregunta invierto?")
    .linea("Escribe el mínimo y el máximo de la ESCALA, aunque nadie los haya marcado.")
    lo <- .leer_valor("Mínimo, por ejemplo 1: "); hi <- .leer_valor("Máximo, por ejemplo 5: ")
    z <- completa[[a]]; if (lo >= hi || any(z < lo | z > hi, na.rm = TRUE)) stop("Hay respuestas fuera de ese rango. Revisa el mínimo y el máximo.", call. = FALSE)
    e <- paste(.ncod(lo + hi), "-", R(a)); sug <- paste0(a, "_inv"); div <- FALSE; que <- paste(a, "invertida")
  }
  nom <- .nombre_nuevo(completa, sug)
  cod <- c(paste(R(nom), "<-", e), if (div) paste0(R(nom), "[!is.finite(", R(nom), ")] <- NA"))
  poner <- function(b) { for (l in cod) eval(parse(text = gsub("BASE", "b", l, fixed = TRUE))); b }
  if (any(grepl("BASE", unlist(c(names(completa), nom)), fixed = TRUE))) stop("Hay una variable con la palabra BASE en su nombre. Cámbiaselo primero.", call. = FALSE)
  base <- poner(base); completa <- poner(completa); r <- .ref(nom); x <- base[[nom]]
  .hacer(paste0("Crear ", nom, ": ", que), c(gsub("BASE", "base", cod, fixed = TRUE), paste0(gsub("BASE", "base_completa", cod, fixed = TRUE), .copia),
         if (is.numeric(x)) paste0("summary(", r, ")") else paste0("table(", r, ", useNA = \"ifany\")")), NULL)
  cat("\nListo: creé la variable ", nom, " (", que, ").\n", sep = "")
  if (is.numeric(x) && any(!is.na(x))) cat("Promedio ", .num(mean(x, na.rm = TRUE)), ". Va de ", .corto(round(min(x, na.rm = TRUE), 2)), " a ", .corto(round(max(x, na.rm = TRUE), 2)), ". Sin dato: ", sum(is.na(x)), ".\n", sep = "")
  else .como_quedo(x)
  if (k == 1 && o == 1) .linea("Si sale negativo, ", a, " es menor que ", z, ".")
  cat("Aparece con ese nombre en las listas de variables.\n")
  list(base = base, completa = completa)
}

inicio <- function(base = NULL) {
  nombre <- paste(deparse(substitute(base)), collapse = "")
  if (is.null(base)) base <- tryCatch(.elegir_base(), error = function(e) { cat("\n", conditionMessage(e), "\n", sep = ""); NULL })
  else .reiniciar(.carga_abierta(nombre, base))
  if (is.null(base)) return(invisible())
  base <- completa <- as.data.frame(base)
  repeat {
    if (!is.null(.sesion$filtro))
      cat("\n[Filtro activo: ", .sesion$filtro, ". ", nrow(base), " de ", nrow(completa), " casos]\n", sep = "")
    k <- length(.sesion$pasos)
    t <- .elegir("¿QUÉ QUIERES HACER?",
                 c("Describir una variable: promedio, mediana, porcentajes",
                   "Tablas: frecuencias, contingencia y promedios por grupo",
                   "Inferencia: probar una hipótesis (t, ANOVA, proporciones, chi cuadrado)",
                   "Relacional: ver si dos o más variables van juntas (correlación, regresión)",
                   "Riesgos: risk ratio, odds ratio y hazard ratio",
                   "Gráficos",
                   "Preparar la base: revisarla, verla, filtrar, agrupar, corregir o crear variables",
                   "Calcular un tamaño de muestra",
                   paste0("Ver la sintaxis de R de lo que hice, en un script nuevo (llevas ", k, if (k == 1) " paso anotado)" else " pasos anotados)")), "Salir")
    if (t == 0) {
      if (!.sesion$guardada) {
        g <- .elegir("¿Te muestro la sintaxis de R antes de salir?", c("Sí, en un script nuevo", "No"), "Volver al menú")
        if (g == 0) next
        if (g == 1) ver_sintaxis()
      }
      cat("Listo. Para volver, escribe inicio()\n"); return(invisible())
    }
    if (t == 9) { ver_sintaxis(); next }
    tryCatch({
      if (t == 7) {
        q <- .elegir("¿QUÉ LE HAGO A LA BASE?",
                     c("Revisar qué variables hay y cuántos datos faltan", "Verla como planilla (se abre aparte)",
                       "Filtrar: elegir qué casos mantener", "Agrupar: crear intervalos o juntar categorías",
                       "Corregir: reemplazar valores, homogeneizar nombres, cambiar tipos, quitar repetidos",
                       "Crear una variable nueva: una cuenta, un puntaje o un Sí/No"))
        if (q == 0) .volver()
        if (q == 1) .hacer("Revisar la base", c("str(base)", "summary(base)", "colSums(is.na(base))   # datos perdidos"), revisar(base))
        if (q == 2) ver_base(base)
        if (q == 3) base <- .preguntar_filtro(base, completa)
        if (q >= 4) { r <- list(.menu_agrupar, .menu_corregir, .menu_nueva)[[q - 3]](base, completa); base <- r$base; completa <- r$completa }
      } else if (t == 8) {
        N <- suppressWarnings(as.numeric(gsub("[. ]", "", .leer("¿Cuántas personas hay en la población? (Enter si es enorme): "))))
        if (is.na(N)) N <- Inf
        .hacer("Tamaño de muestra (95% de confianza, 5 puntos de error)",
               c(paste0("N <- ", format(N, scientific = FALSE), "   # población"), "n0 <- qnorm(0.975)^2 * 0.5 * 0.5 / 0.05^2",
                 "ceiling(n0 / (1 + (n0 - 1) / N))"), muestra(N))
      } else {
        base <- .preguntar_filtro(base, completa)
        list(.menu_descriptivo, .menu_tablas, .menu_inferencia, .menu_relacional, .menu_riesgo, .menu_graficos)[[t]](base)
      }
      .leer("Aprieta Enter para seguir ")
    }, volver = function(e) NULL,
       error = function(e) cat("\nNo se pudo: ", conditionMessage(e), "\n", sep = ""))
  }
}

# ---------- 11. Práctica y ayuda ----------

# Datos INVENTADOS, solo para practicar
base_ejemplo <- function() {
  set.seed(2026); n <- 120
  grupo <- rep(c("Control", "Taller"), each = n / 2)
  region <- sample(c("Norte", "Centro", "Sur"), n, TRUE)
  edad <- round(runif(n, 25, 55)); antes <- round(rnorm(n, 60, 10))
  despues <- round(antes - ifelse(grupo == "Taller", 7, 1) + rnorm(n, 0, 7))
  sesiones <- pmin(8, pmax(0, round(rnorm(n, 5, 2))))
  crianza <- round(40 + 3 * sesiones + 0.2 * edad + rnorm(n, 0, 7))
  termino <- ifelse(runif(n) < ifelse(grupo == "Taller", .75, .55), "Sí", "No")
  crianza[c(7, 80)] <- NA
  # semanas hasta que dejó el taller; quien lo terminó llegó a la 8
  semanas <- ifelse(termino == "Sí", 8, sample(1:7, n, TRUE))
  data.frame(grupo, region, edad, estres_antes = antes, estres_despues = despues,
             sesiones, crianza, termino, semanas)
}

ayuda <- function() {
  cat('
¿QUÉ QUIERO HACER?                 QUÉ ESCRIBO
---------------------------------------------------------------------------
MENÚ PASO A PASO                   inicio()
Filtrar (también en el menú)       mujeres <- subset(base, sexo == "Mujer" & edad > 30)
Agrupar un número en tramos        base$edad_tramos <- agrupar(base$edad, c(30, 45))
Ver lo hecho como código de R      ver_sintaxis()
Guardarlo en un archivo            guardar_sintaxis("mi_analisis.R")
Abrir Excel, CSV, SPSS o Stata     base <- abrir()
Ver la base como planilla          ver_base(base)
Revisar las variables              revisar(base)
Media, mediana o moda              media(base$edad)   mediana()   moda()
Todos los descriptivos             descriptivos(base$edad)
Contar categorías                  frecuencias(base$region)

Comparar 2 grupos (t)              comparar_medias(crianza ~ grupo, base)
Antes y después (t pareada)        comparar_antes_despues(base$antes, base$despues)
Comparar 3 o más grupos (ANOVA)    comparar_varios(crianza ~ region, base)

Tabla de contingencia              contingencia(base$grupo, base$termino, "fila")
Promedios por grupo                promedios_por_grupo(edad ~ region, base)
Cruzar 2 categorías (chi²)         chi_cuadrado(base$grupo, base$termino)
Un porcentaje contra una meta      proporcion(106, 290, meta = 0.36)
Comparar 2 porcentajes             proporcion(c(18, 31), c(168, 164))

Risk ratio y odds ratio            riesgo_relativo(c(18, 31), c(168, 164))   odds_ratio(...)
Odds ratio ajustado (logística)    regresion_logistica(base$termino == "No", c("grupo", "edad"), base)
Hazard ratio (Cox)                 hazard_ratio(base$semanas, base$termino == "No", base$grupo)

Relación entre 2 números           correlacion(base$sesiones, base$crianza)
Explicar un resultado              regresion(crianza ~ sesiones + edad, base)
Agregar variables por pasos        regresion_jerarquica(y ~ a, y ~ a + b, base)
Una cola (menor o mayor)           agrega cola = "izquierda" o cola = "derecha"
                                   comparar_medias(crianza ~ grupo, base, cola = "derecha")
Tamaño de muestra                  muestra(626)

Gráficos                           histograma(base$edad)
                                   barras(base$region)   torta(base$region)
                                   cajas(crianza ~ grupo, base)
                                   dispersion(crianza ~ sesiones, base)
                                   linea(crianza ~ sesiones, base)
---------------------------------------------------------------------------
¿Resultado numérico y 2 grupos? t.   ¿3 o más grupos? ANOVA.
¿Dos categorías? chi cuadrado.       ¿Dos números? correlación.
Practica con:  base <- base_ejemplo()

')
}

cat("Funciones cargadas. Escribe inicio() para abrir el menú, o ayuda() para ver la lista.\n")
