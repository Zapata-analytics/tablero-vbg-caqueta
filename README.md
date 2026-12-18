# Tablero analítico en Shiny – Diagnóstico de VBG en el sur del Caquetá

Pastoral Social, Arquidiócesis de Florencia · Proyecto Caminos Solidarios · Con el apoyo de ACNUR · Diciembre de 2026

Versión complementaria del tablero oficial en Data Studio
(https://datastudio.google.com/reporting/f61f6478-f926-474a-84bc-c4bcfbe1d4b3).
Usa los mismos datos agregados y anonimizados del Anexo B del Producto 4.

## Contenido

- `app/app.R`: la aplicación.
- `app/data/`: datos en CSV (las cifras entre 1 y 4 ya vienen suprimidas).
- `app/www/logo.png`: logo de Cáritas – Pastoral Social.
- `publicar.R`: pasos para probar, exportar con Shinylive y revisar.

## Páginas

1. Panorama: cifras clave, mapa con el semáforo de riesgo y tabla de riesgo y capacidad.
2. Datos oficiales: filtros por indicador, municipio y periodo; gráficos; tabla; descarga en CSV.
3. Riesgos y capacidad: matriz por componente (Tabla 5 del informe), riesgo frente a capacidad, perfil municipal, riesgos por grupo, formas de VBG, barreras y alertas tempranas.
4. Tasas: tasa promedio anual de casos notificados por 100.000 habitantes, 2022–2025 (cálculo propio con población DANE 2026).
5. Recomendaciones: filtros por prioridad, plazo y estado.
6. Notas metodológicas: lectura de los datos, fuentes y cobertura.

## Publicar en GitHub Pages

1. Ejecutar `publicar.R` en RStudio. Se crea la carpeta `docs/`.
2. Crear un repositorio en la organización Zapata Analytics (por ejemplo, `tablero-vbg-caqueta`) y subir todo el proyecto, incluida `docs/`.
3. En el repositorio: Settings > Pages > Source: "Deploy from a branch", rama `main`, carpeta `/docs`.
4. El tablero queda en `https://<organización>.github.io/tablero-vbg-caqueta/`.

## Actualizar los datos

Reemplazar los CSV de `app/data/` con los mismos nombres y columnas, volver a ejecutar el paso 3 de `publicar.R` y subir de nuevo la carpeta `docs/`. Mantener la regla de supresión: ninguna cifra entre 1 y 4.

## Notas

- La primera carga en el navegador tarda entre 20 y 60 segundos, porque R se descarga y corre en el navegador de quien abre la página.
- El mapa usa teselas de OpenStreetMap y necesita conexión a internet.
- El repositorio y el sitio son públicos: solo deben contener datos agregados.
