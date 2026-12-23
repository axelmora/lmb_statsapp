# Archivos de datos que la app ya no lee

Generado en la Fase 5 (paso 5.3). **No se borró ninguno**: el encargo pide conservarlos.
Todos están en `data/cache/` y en git. Suman 65 archivos y 3.6 MB.

Desde la migración, la app solo lee de `data/cache/` estos archivos, que no están en Gold:
`team_colors_nte.rds`, `team_colors_sur.rds` (activos visuales), y
`rosters.rds` y `trans.rds` (rosters y transacciones de v3, decisiones D7 y D8).
Además lee `data/lmb_gold.duckdb` y `data/static/venue_capacity.csv` (D9b).

Las carpetas `data/raw/` y `data/processed/` están vacías.

`logos.rds` dejó de leerse el 2026-12-23: los logos de ambas ligas están en
`data/static/team_logos.csv` (las rutas viejas apuntaban a `www/img/logos/`).

## Copias v3 de tablas que ahora vienen de Gold

| Archivo | KB |
|---|---:|
| `fielding.rds` | 700 |
| `game_logs.rds` | 24 |
| `hitting.rds` | 776 |
| `hitting_cp.rds` | 164 |
| `hitting_cp_cum.rds` | 60 |
| `hth_nte.rds` | 4 |
| `hth_nte_matrix.rds` | 4 |
| `hth_sur.rds` | 4 |
| `hth_sur_matrix.rds` | 4 |
| `nte_leader_long.rds` | 4 |
| `pAdj_Master.rds` | 4 |
| `park_factors.rds` | 4 |
| `pitching.rds` | 840 |
| `pitching_cp.rds` | 152 |
| `pitching_cp_cum.rds` | 72 |
| `pos_adj.rds` | 4 |
| `RpAdj_Master.rds` | 4 |
| `RpW_Master.rds` | 4 |
| `stan_lmb.rds` | 4 |
| `stan_nte.rds` | 4 |
| `stan_sur.rds` | 4 |
| `sur_leader_long.rds` | 4 |
| `team_fielding.rds` | 16 |
| `team_hitting.rds` | 32 |
| `team_pitching.rds` | 32 |
| `teams.rds` | 4 |
| `teams_ref.rds` | 4 |
| `totals.rds` | 4 |
| `venues.rds` | 4 |
| `venues_cap.rds` | 4 |
| `weights_data.rds` | 4 |
| `woba_fipc.rds` | 4 |

## Extractos por temporada (2024, 2025)

| Archivo | KB |
|---|---:|
| `att_2025.rds` | 4 |
| `fielding_2025.rds` | 136 |
| `hitting_2025.rds` | 144 |
| `hitting_cp_2025.rds` | 16 |
| `lmb_att_24.rds` | 4 |
| `lmb_pace_24.rds` | 4 |
| `lmb_pace_venue_24.rds` | 4 |
| `lmb_trans_data_2025.rds` | 48 |
| `logs_2025.rds` | 16 |
| `mexican_players_missing_2025.rds` | 8 |
| `pace_2025.rds` | 4 |
| `pace_venue_2025.rds` | 4 |
| `pitching_2025.rds` | 176 |
| `pitching_cp_2025.rds` | 16 |
| `recycled_foreign_players_2025.rds` | 4 |
| `rosters_2025.rds` | 12 |
| `team_fielding2025.rds` | 8 |
| `team_hitting_2025.rds` | 12 |
| `team_pitching_2025.rds` | 12 |

## Análisis puntuales (no los carga ninguna versión de la app)

| Archivo | KB |
|---|---:|
| `away_at_tijuana.rds` | 4 |
| `away_at_tj_by_team.rds` | 4 |
| `Barymer_Strotman.rds` | 4 |
| `bravos_home_summarys.rds` | 4 |
| `gt_probables.rds` | 8 |
| `last_Braymer_Strotman.rds` | 4 |
| `leo_yuc_batting_at_leo.rds` | 4 |
| `leo_yuc_pitching_at_leo.rds` | 4 |
| `park_factors_report.rds` | 4 |
| `recycled_hitters.rds` | 4 |
| `recycled_pitchers.rds` | 4 |
| `tij_at_each_team.rds` | 4 |
| `toros_away.rds` | 4 |
| `toros_home.rds` | 4 |

## Antes de borrarlos

- `scripts/parity_v3_vs_gold.R` lee las copias v3 para comparar con Gold; si se borran, ese script deja de funcionar.
- `daily_etl.R` (ETL v3) todavía genera varios de estos archivos (`hitting.rds`, `pitching.rds`, `game_logs.rds`, `lmb_att_24.rds`…). Los escribe en el directorio de trabajo, no en `data/cache/`; si ese ETL sigue corriendo y sus archivos se copian a `data/cache/`, volverán a aparecer.
- El Asistente ya no busca `data/rag_embeddings.rds` (nunca existió): el glosario va directo en su prompt. Ver `docs/chatbot_mejoras.md`.
