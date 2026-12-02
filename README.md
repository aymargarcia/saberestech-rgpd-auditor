# 🛡️ SABERES·TECH | Auditor & Sanitizador RGPD Pre-NEXO

Solución de auditoría, detección inteligente de datos personales (PII) y seudonimización en el borde (*Edge / 5G MEC*) diseñada para garantizar el **cumplimiento del RGPD desde el diseño** antes de ingestar datos en plataformas analíticas como **Power BI** o **Microsoft Fabric**.

![Panel Auditor RGPD Pre-NEXO](./img/dashboard_rgpd.png)
---

## 🏗️ Arquitectura del Pipeline

```text
ERP / CRM (CSV) ──▶ Pentaho PDI (ETL + Hash Integridad) ──▶ R / Shiny + IA NLP (udpipe) ──▶ CSV Sanitizado (NEXO / Power BI)
