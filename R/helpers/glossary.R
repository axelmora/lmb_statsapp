# ======================================================
# LMB Analytics - Short glossary shown as header tooltips
# Keys are column names as published by Gold (or as relabelled by a module).
# ======================================================

glossary <- c(
  # Hitting basics
  GP = "Juegos jugados", PA = "Apariciones al plato", AB = "Turnos al bate", H = "Hits",
  `1B` = "Sencillos", `2B` = "Dobles", `3B` = "Triples", HR = "Jonrones", R = "Carreras anotadas",
  RBI = "Carreras producidas", BB = "Bases por bolas", IBB = "Bases por bolas intencionales",
  K = "Ponches", HBP = "Golpeado por lanzamiento", SB = "Bases robadas", CS = "Atrapado robando",
  `SB%` = "Porcentaje de éxito en robos", SF = "Elevados de sacrificio", SH = "Toques de sacrificio",
  TB = "Bases totales", LOB = "Corredores dejados en base", GO = "Roletazos de out", AO = "Elevados de out",
  `GO/AO` = "Roletazos entre elevados", `AB/HR` = "Turnos por jonrón",
  AVG = "Promedio de bateo: H / AB", OBP = "Porcentaje de embasado", SLG = "Slugging: bases totales / AB",
  OPS = "OBP + SLG", ISO = "Poder aislado: SLG − AVG", BABIP = "Promedio en bolas en juego",
  `K%` = "Ponches por aparición al plato (%)", `BB%` = "Bases por bolas por aparición al plato (%)",
  `BB/K` = "Bases por bolas entre ponches", HRPCT = "Jonrones por aparición al plato (%)",
  # Hitting advanced / value
  wOBA = "Weighted On-Base Average: valor de cada forma de llegar a base, con pesos de la liga",
  wRAA = "Carreras por encima del promedio según wOBA", wRC = "Carreras creadas ponderadas",
  `wRC+` = "Carreras creadas ajustadas; 100 = promedio de la liga",
  BatRuns = "Carreras de bateo sobre el promedio", BsR = "Carreras por corrido de bases",
  PosAdj = "Ajuste por posición defensiva (carreras)", TZR = "Carreras defensivas (Total Zone)",
  TZR_final = "Carreras defensivas finales", mWAR_bat = "Victorias sobre reemplazo por bateo",
  mWAR = "Victorias sobre un jugador de reemplazo (modelo propio)",
  RE24 = "Carreras sobre lo esperado según la base-out (RE24)",
  WPA = "Probabilidad de victoria añadida", LI = "Índice de presión promedio (Leverage Index)",
  pLI = "Leverage Index promedio por aparición", `WPA/LI` = "WPA ajustado por presión",
  Clutch = "Rendimiento en momentos de presión respecto a lo normal",
  `Swing%` = "Swings por pitcheo (%)", `Whiff%` = "Swings sin contacto (%)",
  `Contact%` = "Contacto por swing (%)", `SwStr%` = "Strikes con swing sin contacto (%)",
  `CSW%` = "Strikes cantados más swings sin contacto (%)", `CStr%` = "Strikes cantados (%)",
  `Pull%` = "Bolas bateadas a la banda natural (%)", `Center%` = "Bolas bateadas al centro (%)",
  `Oppo%` = "Bolas bateadas a la banda contraria (%)",
  # Pitching
  GS = "Juegos iniciados", IP = "Innings lanzados (notación de beisbol)", W = "Ganados", L = "Perdidos",
  SV = "Salvamentos", SVO = "Oportunidades de salvamento", HLD = "Holds", BS = "Salvamentos desperdiciados",
  ER = "Carreras limpias", BF = "Bateadores enfrentados", WP = "Lanzamientos descontrolados",
  CG = "Juegos completos", SHO = "Blanqueadas", QS = "Aperturas de calidad", `QS%` = "Aperturas de calidad (%)",
  ERA = "Efectividad: carreras limpias por 9 innings", WHIP = "(BB + H) por inning",
  `K/9` = "Ponches por 9 innings", `BB/9` = "Bases por bolas por 9 innings", `HR/9` = "Jonrones por 9 innings",
  `H/9` = "Hits por 9 innings", `K/BB` = "Ponches entre bases por bolas", `K-BB%` = "K% − BB%",
  `HR%` = "Jonrones por bateador enfrentado (%)",
  FIP = "Fielding Independent Pitching: efectividad esperada por K, BB, HBP y HR",
  xFIP = "FIP con jonrones normalizados", pFIP = "FIP ajustado por parque",
  `ERA-` = "ERA relativa a la liga; 100 = promedio, menos es mejor",
  `FIP-` = "FIP relativo a la liga; 100 = promedio, menos es mejor",
  `xFIP-` = "xFIP relativo a la liga; 100 = promedio, menos es mejor",
  RA9 = "Carreras permitidas por 9 innings", RAA9 = "Carreras sobre el promedio por 9 innings",
  RE24_pit = "Carreras evitadas según la base-out (RE24)", NP = "Número de pitcheos",
  # Fielding
  INN = "Innings a la defensiva", TC = "Oportunidades totales", PO = "Outs realizados", A = "Asistencias",
  E = "Errores", DP = "Doble plays", TP = "Triple plays", `F%` = "Porcentaje de fildeo",
  `RF/G` = "Factor de alcance por juego", `RF/9` = "Factor de alcance por 9 innings",
  `CS%` = "Porcentaje de robos frustrados", PB = "Passed balls", CERA = "Efectividad con el receptor",
  DRS_proxy = "Aproximación a carreras salvadas a la defensiva",
  # Teams
  BaseRuns = "Carreras esperadas según BaseRuns", BaseRuns_diff = "Carreras reales − BaseRuns"
)

# Header renderer: the label with its definition as a native tooltip.
glossary_header <- function(label, key) {
  def <- glossary[key]
  if (is.na(def)) return(label)
  htmltools::tags$span(class = "lmb-gloss", title = unname(def), label)
}
