# Práctica Grupo 10 — R para Procesamiento del Lenguaje Natural (PLN)

Grado en Ciencia de Datos e Inteligencia Artificial — Universidad Politécnica de Madrid (UPM)  
Curso 2026–2027 · Asignatura: Procesamiento del Lenguaje Natural

## Descripción

Repositorio del Grupo 10 para la práctica de **Procesamiento de Lenguaje Natural en R**, centrada en el **Código Civil** (fuente: `https://www.conceptosjuridicos.com/codigo-civil/`). El proyecto abarca:

1. Construcción de un corpus en `quanteda` con estructura jerárquica y `docvars` (`Libro`, `Título`, `Capítulo`, `Sección`, `Artículo`, `Contexto`), guardado en `.rds`.
2. Análisis de similaridad y dendrogramas con distancias euclídeas (primero sobre el texto de los artículos y después sobre `Contexto` + documento).
3. Extracción y comparación del top 20 de entidades/sintagmas más frecuentes con `spacyr` (`spacy_extract_entity()`) y `udpipe` (`keywords_rake()`), incluyendo su intersección.

## Equipo y autoría

| Nombre | Correo UPM | GitHub del proyecto | Tareas / % autoría |
| :--- | :--- | :--- | :--- |
| [Nicolás Sánchez Castelo] | [nicolas.sanchezc@alumnos.upm.es] | [URL] | [Bloque 1 — 100 %] |
| [Nombre 2] | [correo2@alumnos.upm.es] | [URL] | [Bloque 2 — 100 %] |
| [Nombre 3] | [correo3@alumnos.upm.es] | [URL] | [Bloque 3 — 100 %] |
| [Nombre 4] | [correo4@alumnos.upm.es] | [URL] | [Pruebas y Rmd — 100 %] |

*Representante del grupo (entrega y notificación):* [Nombre del representante]

## Estructura del repositorio y entrega

La entrega final se empaqueta como `prácticaG10.zip` con la siguiente organización:

```text
prácticaG10/
├── memoria.Rmd          # Fuente del informe reproducible
├── memoria.pdf          # Memoria generada a partir del Rmd
├── fuentes/             # Scripts .R (al menos uno por pregunta)
├── datos/               # Datos de entrada y corpus .rds
├── pruebas/             # Scripts de prueba unitaria y de integración
└── resultados/          # Salidas, tablas truncadas y figuras
