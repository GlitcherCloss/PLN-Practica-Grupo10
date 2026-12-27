# Práctica Grupo 10 — R para Procesamiento del Lenguaje Natural (PLN)

Grado en Ciencia de Datos e Inteligencia Artificial — Universidad Politécnica de Madrid (UPM)  
Curso 2026–2027 · Asignatura: Procesamiento del Lenguaje Natural

## Descripción

Repositorio del Grupo 10 para la práctica de **Procesamiento de Lenguaje Natural en R**, centrada en el **Código Civil** (fuente: `https://www.conceptosjuridicos.com/codigo-civil/`). El proyecto abarca:

1. Construcción de un corpus en `quanteda` con estructura jerárquica y `docvars` (`Libro`, `Título`, `Capítulo`, `Sección`, `Artículo`, `Contexto`), guardado en `.rds`.
2. Análisis de similaridad y dendrogramas con distancias euclídeas (primero sobre el texto de los artículos y después sobre `Contexto` + documento).
3. Extracción y comparación del top 20 de entidades/sintagmas más frecuentes con `spacyr` (`spacy_extract_entity()`) y `udpipe` (`keywords_rake()`), incluyendo su intersección.

## Equipo y autoría

| Nombre | Correo UPM | Usuario de GitHub | Tareas / % autoría |
| :--- | :--- | :--- | :--- |
| Nicolás Sánchez Castelo | nicolas.sanchezc@alumnos.upm.es | Nicsancas | Bloque 1: Extracción y limpieza — 50 % · Gestión de repo y PRs |
| Chenxi Bai | c.bai@alumnos.upm.es | [Usuario] | Bloque 1: Corpus `quanteda`, `docvars` y `.rds` — 50 % |
| Julián Camarena | julian.camarena@alumnos.upm.es | [Usuario] | Bloque 2: Distancias euclídeas y dendrogramas — 100 % |
| Nikhil Mirpuri | nikhil.msadhwani@alumnos.upm.es | [Usuario] | Bloque 3: Entidades con `spacyr` y `udpipe` — 50 % |
| José Luis García Arocas | jl.garcia.arocas@alumnos.upm.es | [Usuario] | [Bloque 3: Comparativa top 20 e intersección — 50 %] |
| Hao Qin Zhang | haoqin.zhang@alumnos.upm.es | [Usuario] | [Pruebas (`pruebas/`), memoria RMarkdown y empaquetado `.zip` — 100 %] |

*Representante del grupo (entrega y notificación):* Nicolás Sánchez Castelo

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
