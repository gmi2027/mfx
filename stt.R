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

guardar_sintaxis <- function(archivo = NULL) {
  if (length(.sesion$pasos) == 0) { cat("\nTodavía no hay análisis para guardar.\n"); return(invisible()) }
  if (is.null(archivo)) archivo <- paste0("sintaxis_", format(Sys.time(), "%Y-%m-%d_%H%M%S"), ".R")
  fac <- .sesion$factores[names(.sesion$factores) %in% .sesion$usadas]
  carga <- .sesion$carga; activas <- grepl("^base <- ", carga)
  paq <- unique(unlist(regmatches(carga[activas], gregexpr("(foreign|haven|readxl)(?=::)", carga[activas], perl = TRUE))))
  carga[activas] <- gsub("(foreign|haven|readxl)::", "", carga[activas])
  if (identical(carga, "practica")) {   # la base inventada se guarda como CSV, al lado
    csv <- file.path(dirname(archivo), "base_practica.csv")
    write.csv(base_ejemplo(), csv, row.names = FALSE, fileEncoding = "UTF-8")
    carga <- paste0("base <- read.csv(", .txt(normalizePath(csv, winslash = "/")), ", fileEncoding = \"UTF-8\")")
  }
  if (any(grepl("coxph(", unlist(.sesion$pasos), fixed = TRUE))) paq <- c(paq, "survival")
  l <- c("# Prueba de datos 1", "# Hecha con apoyo de stt.R, mi menú de funciones", "",
         if (length(paq) > 0) c("# Paquetes: los instala solo si faltan", paste0("if (!requireNamespace(\"", paq, "\", quietly = TRUE)) install.packages(\"", paq, "\")"),
                                paste0("library(", paq, ")"), ""),
         "# Abrir la base", carga,
         if (length(fac) > 0) c("", "# Poner las etiquetas a las categorías", unname(fac)),
         if (any(grepl("base_completa", unlist(.sesion$pasos), fixed = TRUE))) c("", "base_completa <- base   # copia con todos los casos"), "",
         unlist(.sesion$pasos))
  con <- file(archivo, open = "wb"); on.exit(close(con))
  writeLines(enc2utf8(l), con, useBytes = TRUE)
  .sesion$guardada <- TRUE
  cat("\nListo: guardé", length(.sesion$pasos), "análisis en\n ", normalizePath(archivo, winslash = "/"), "\n")
  if (interactive()) try(utils::file.edit(archivo), silent = TRUE)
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

.menu_descriptivo <- function(b, tipo) {
  num <- tipo == "numerica"
  n <- .elegir("¿Qué necesitas?", if (num) c("Todos los descriptivos", "Media", "Mediana", "Moda",
                                             "Tabla de frecuencias y porcentajes")
                                  else c("Tabla de frecuencias y porcentajes", "Moda"))
  if (n == 0) .volver()
  v <- .elegir_variable(b, tipo, "¿Qué variable?"); r <- .ref(v); x <- b[[v]]
  que <- if (num) c("todos", "media", "mediana", "moda", "frec")[n] else c("frec", "moda")[n]
  switch(que,
    todos = .hacer(paste("Descriptivos de", v),
                   c(paste0("summary(", r, ")"), paste0("sd(", r, ", na.rm = TRUE)"),
                     paste0("t.test(", r, ")$conf.int   # IC 95% de la media")), descriptivos(x)),
    media = .hacer(paste("Media de", v), paste0("mean(", r, ", na.rm = TRUE)"), media(x)),
    mediana = .hacer(paste("Mediana de", v), paste0("median(", r, ", na.rm = TRUE)"), mediana(x)),
    moda = .hacer(paste("Moda de", v, "(el primero de la lista)"),
                  paste0("sort(table(", r, "), decreasing = TRUE)"), moda(x)),
    frec = {
      tr <- is.numeric(x) && length(unique(x[!is.na(x)])) > 10
      .hacer(paste("Tabla de frecuencias de", v),
             c(paste0("tabla <- table(", if (tr) paste0("cut(", r, ", pretty(", r, ", 6), include.lowest = TRUE)") else r, ")"),
               "tabla", "round(100 * prop.table(tabla), 1)   # porcentajes"), frecuencias(x))
    })
}

.elegir_cola <- function(distinto, menor, mayor) {
  n <- .elegir("¿QUÉ HIPÓTESIS QUIERES PROBAR? (decídelo antes de ver los datos)",
               c(paste0(distinto, " (dos colas, es lo habitual)"), paste0(menor, " (una cola, a la izquierda)"),
                 paste0(mayor, " (una cola, a la derecha)")))
  if (n == 0) .volver()
  c("dos", "izquierda", "derecha")[n]
}

.menu_inferencia <- function(b, tipo) {
  if (tipo == "numerica") {
    n <- .elegir("¿Qué comparación quieres hacer?",
                 c("Dos grupos distintos (t de Student)", "Antes y después, las mismas personas (t pareada)",
                   "Tres o más grupos (ANOVA)"))
    if (n == 0) .volver()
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
    n <- .elegir("¿Qué quieres saber?",
                 c("Si dos categorías están relacionadas (chi cuadrado)",
                   "Prueba de proporciones: un porcentaje, solo o contra una meta",
                   "Prueba de proporciones: comparar un porcentaje entre dos grupos"))
    if (n == 0) .volver()
    if (n == 1) return(.cruce(b))
    v <- .elegir_variable(b, tipo, "¿Qué variable?")
    x <- .sin_na(b[[v]]); cat_ <- sort(unique(as.character(x)))
    k <- .elegir("¿El porcentaje de cuál categoría?", cat_)
    if (k == 0) .volver()
    if (n == 3) {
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

.menu_riesgo <- function(b, tipo) {
  n <- .elegir("¿QUÉ RAZÓN QUIERES CALCULAR?",
    c("Risk ratio (riesgo relativo): cuánto más o menos probable es algo en un grupo",
      "Odds ratio: compara chances; es el que se usa en casos y controles",
      "Odds ratio ajustado por otras variables (regresión logística)",
      "Hazard ratio: qué tan rápido va ocurriendo algo; necesita una variable de tiempo",
      "Escribir los números a mano, por ejemplo 18 de 168 contra 31 de 164"))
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

.menu_relacional <- function(b, tipo) {
  if (tipo == "categorica") return(.cruce(b))
  n <- .elegir("¿Qué relación?", c("Correlación entre dos variables (Pearson)",
                                   "Correlación por orden (Spearman)",
                                   "Regresión con una o más variables",
                                   "Regresión jerárquica, por pasos"))
  if (n == 0) .volver()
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

.menu_graficos <- function(b, tipo) {
  if (tipo == "categorica") {
    n <- .elegir("¿Qué gráfico?", c("Barras (pilares)", "Torta"))
    if (n == 0) .volver()
    v <- .elegir_variable(b, tipo, "¿Qué variable?"); ti <- paste0(", main = ", .txt(v), ")")
    if (n == 1) return(.hacer(paste("Gráfico de barras de", v),
      paste0("barplot(100 * prop.table(table(", .ref(v), ")), ylab = \"Porcentaje\"", ti), barras(b[[v]], titulo = v)))
    return(.hacer(paste("Gráfico de torta de", v), paste0("pie(table(", .ref(v), ")", ti), torta(b[[v]], titulo = v)))
  }
  n <- .elegir("¿Qué gráfico?", c("Histograma", "Cajas por grupo", "Nube de puntos", "Línea"))
  if (n == 0) .volver()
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
.pedir_condicion <- function(b) {
  v <- .elegir_variable(b, "cualquiera", "¿Por qué variable quieres filtrar?"); x <- b[[v]]
  r <- paste0("base_completa$", .nom(v))
  if (is.numeric(x)) {
    cat("\n", v, " va de ", .corto(min(x, na.rm = TRUE)), " a ", .corto(max(x, na.rm = TRUE)), ".\n", sep = "")
    k <- .elegir(paste0("¿Cuáles casos quieres MANTENER? Los que tienen ", v, "..."),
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
    cat("\n¿Cuáles quieres MANTENER?\n"); cat(paste0("  ", seq_along(g), ". ", g), sep = "\n"); cat("  0. Volver\n")
    n <- suppressWarnings(as.numeric(strsplit(.leer("Escribe uno o más números separados por coma: "), "[, ]+")[[1]]))
    if (length(n) == 1 && !is.na(n) && n == 0) .volver()
    if (length(n) > 0 && all(n %in% seq_along(g))) break
    cat("No entendí. Por ejemplo: 1,3\n")
  }
  e <- g[unique(n)]
  list(si = ifelse(is.na(x), NA, as.character(x) %in% e),
       cod = if (length(e) == 1) paste(r, "==", .txt(e)) else paste0(r, " %in% ", .cols(e)),
       dice = paste(v, "=", paste(e, collapse = " o ")))
}

# Arma el filtro completo, con condiciones encadenadas. Siempre parte de todos los casos.
.menu_filtro <- function(completa) {
  f <- .pedir_condicion(completa)
  repeat {
    k <- .elegir(paste0("Vas a mantener: ", f$dice, "  (", sum(f$si, na.rm = TRUE), " de ", nrow(completa), " casos)\n¿Agrego otra condición?"),
                 c("No, aplicar el filtro así", "Sí, con Y: tienen que cumplir las dos cosas", "Sí, con O: basta con que cumplan una"), "Cancelar el filtro")
    if (k == 0) .volver()
    if (k == 1) break
    g <- tryCatch(.pedir_condicion(completa), volver = function(e) NULL)
    if (is.null(g)) next
    y <- k == 2; op <- if (y) "&" else "|"
    p <- !is.null(f$op) && f$op != op   # paréntesis solo si se mezclan Y con O
    f <- list(si = if (y) f$si & g$si else f$si | g$si,
              cod = paste(if (p) paste0("(", f$cod, ")") else f$cod, op, g$cod),
              dice = paste(if (p) paste0("(", f$dice, ")") else f$dice, if (y) "Y" else "O", g$dice), op = op)
  }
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
    t <- .elegir("¿QUÉ TIPO DE DATO QUIERES ANALIZAR?",
                 c("Categoría (sexo, región, sí o no)", "Número (edad, puntaje, ingresos)",
                   "No sé: muéstrame qué variables hay", "Calcular un tamaño de muestra",
                   paste0("Guardar lo que hice como sintaxis de R (llevas ", k, if (k == 1) " análisis anotado)" else " análisis anotados)"),
                   "Ver la base de datos como planilla (se abre aparte)",
                   "Filtrar: elegir qué casos mantener"), "Salir")
    if (t == 0) {
      if (!.sesion$guardada) {
        g <- .elegir("¿Guardo tu sintaxis de R antes de salir?", c("Sí", "No"), "Volver al menú")
        if (g == 0) next
        if (g == 1 && !.guardar_seguro()) next
      }
      cat("Listo. Para volver, escribe inicio()\n"); return(invisible())
    }
    if (t == 5) { .guardar_seguro(); next }
    if (t == 6) { ver_base(base); .leer("Aprieta Enter para volver al menú "); next }
    if (t == 7) {
      base <- tryCatch(.preguntar_filtro(base, completa), volver = function(e) base,
                       error = function(e) { cat("\nNo se pudo: ", conditionMessage(e), "\n", sep = ""); base })
      next
    }
    tryCatch({
      if (t == 3) .hacer("Revisar la base", c("str(base)", "summary(base)", "colSums(is.na(base))   # datos perdidos"), revisar(base))
      else if (t == 4) {
        N <- suppressWarnings(as.numeric(gsub("[. ]", "", .leer("¿Cuántas personas hay en la población? (Enter si es enorme): "))))
        if (is.na(N)) N <- Inf
        .hacer("Tamaño de muestra (95% de confianza, 5 puntos de error)",
               c(paste0("N <- ", format(N, scientific = FALSE), "   # población"), "n0 <- qnorm(0.975)^2 * 0.5 * 0.5 / 0.05^2",
                 "ceiling(n0 / (1 + (n0 - 1) / N))"), muestra(N))
      } else {
        tipo <- c("categorica", "numerica")[t]
        q <- .elegir("¿QUÉ QUIERES HACER?",
                     c("Descriptivo: resumir cómo son los datos",
                       "Prueba de hipótesis (inferencia): saber si una diferencia es más que azar",
                       "Relacional: ver si dos variables van juntas",
                       "Gráficos",
                       if (t == 1) "Riesgos: risk ratio, odds ratio y hazard ratio"))
        if (q == 0) .volver()
        base <- .preguntar_filtro(base, completa)
        list(.menu_descriptivo, .menu_inferencia, .menu_relacional, .menu_graficos, .menu_riesgo)[[q]](base, tipo)
      }
      .leer("Aprieta Enter para seguir ")
    }, volver = function(e) NULL,
       error = function(e) cat("\nNo se pudo: ", conditionMessage(e), "\n", sep = ""))
  }
}

.guardar_seguro <- function() tryCatch({ guardar_sintaxis(); TRUE }, error = function(e) {
  cat("\nNo pude guardar en esta carpeta. Prueba con guardar_sintaxis(file.choose(new = TRUE)).\n"); FALSE })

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
Guardar lo hecho como código de R  guardar_sintaxis()
Abrir Excel, CSV, SPSS o Stata     base <- abrir()
Ver la base como planilla          ver_base(base)
Revisar las variables              revisar(base)
Media, mediana o moda              media(base$edad)   mediana()   moda()
Todos los descriptivos             descriptivos(base$edad)
Contar categorías                  frecuencias(base$region)

Comparar 2 grupos (t)              comparar_medias(crianza ~ grupo, base)
Antes y después (t pareada)        comparar_antes_despues(base$antes, base$despues)
Comparar 3 o más grupos (ANOVA)    comparar_varios(crianza ~ region, base)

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
