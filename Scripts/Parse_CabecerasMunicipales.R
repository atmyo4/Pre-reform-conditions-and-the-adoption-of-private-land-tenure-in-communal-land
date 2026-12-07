# Transcribes "Division Municipal" (Cuadro 1) from
# CabecerasMunicipales-pages-2.pdf (INEGI, Sintesis de Informacion
# geografica del estado de Mexico, 2001) into an Excel file.
# Columns: CLAVE MUNICIPAL, MUNICIPIO, CABECERA MUNICIPAL, POBLACION.

if (!requireNamespace("openxlsx", quietly = TRUE)) install.packages("openxlsx")
library(openxlsx)

municipio <- c(
  "Acambay","Acolman","Aculco","Almoloya de Alquisiras","Almoloya de Juarez",
  "Almoloya del Rio","Amanalco","Amatepec","Amecameca","Apaxco","Atenco",
  "Atizapan","Atizapan de Zaragoza","Atlacomulco","Atlautla","Axapusco",
  "Ayapango","Calimaya","Capulhuac","Coacalco","Coatepec Harinas",
  "Cocotitlan","Coyotepec","Cuautitlan","Chalco","Chapa de Mota",
  "Chapultepec","Chiautla","Chicoloapan","Chiconcuac","Chimalhuacan",
  "Donato Guerra","Ecatepec","Ecatzingo","Huehuetoca","Hueypoxtla",
  "Huixquilucan","Isidro Fabela","Ixtapaluca","Ixtapan de la Sal",
  "Ixtapan del Oro","Ixtlahuaca","Xalatlaco","Jaltenco","Jilotepec",
  "Jilotzingo","Jiquipilco","Jocotitlan","Joquicingo","Juchitepec","Lerma",
  "Malinalco","Melchor Ocampo","Metepec","Mexicalcingo","Morelos",
  "Naucalpan","Nezahualcoyotl","Nextlalpan","Nicolas Romero","Nopaltepec",
  "Ocoyoacac","Ocuilan","Oro, El","Otumba","Otzoloapan","Otzolotepec",
  "Ozumba","Papalotla","Paz, La","Polotitlan","Rayon","San Antonio la Isla",
  "San Felipe del Progreso","San Martin de las Piramides",
  "San Mateo Atenco","San Simon de Guerrero","Santo Tomas",
  "Soyaniquilpan de Juarez","Sultepec","Tecamac","Tejupilco","Temamatla",
  "Temascalapa","Temascalcingo","Temascaltepec","Temoaya","Tenancingo",
  "Tenango del Aire","Tenango del Valle","Teoloyucan","Teotihuacan",
  "Tepetlaoxtoc","Tepetlixpa","Tepotzotlan","Tequixquiac","Texcaltitlan",
  "Texcalyacac","Texcoco","Tezoyuca","Tianguistenco","Timilpan",
  "Tlalmanalco","Tlalnepantla de Baz","Tlatlaya","Toluca","Tonatico",
  "Tultepec","Tultitlan","Valle de Bravo","Villa de Allende",
  "Villa del Carbon","Villa Guerrero","Villa Victoria","Xonacatlan",
  "Zacazonapan","Zacualpan","Zinacantepec","Zumpahuacan","Zumpango",
  "Cuautitlan Izcalli","Valle de Chalco Solidaridad"
)

cabecera <- c(
  "Acambay","Acolman de Nezahualcoyotl","Aculco de Espinoza",
  "Almoloya de Alquisiras","Almoloya de Juarez","Almoloya del Rio",
  "Amanalco de Becerra","Amatepec","Amecameca de Juarez","Apaxco de Ocampo",
  "San Salvador Atenco","Santa Cruz Atizapan","Ciudad Adolfo Lopez Mateos",
  "Atlacomulco de Fabela","Atlautla de Victoria","Axapusco",
  "Ayapango de Gabriel Ramos Millan","Calimaya de Diaz Gonzalez",
  "Capulhuac de Mirafuentes","Coacalco de Berriozabal","Coatepec Harinas",
  "Cocotitlan","Coyotepec","Cuautitlan","Chalco de Diaz Covarrubias",
  "Chapa de Mota","Chapultepec","San Andres Chiautla",
  "Chicoloapan de Juarez","Chiconcuac de Juarez","Chimalhuacan",
  "Donato Guerra","Ecatepec de Morelos","Ecatzingo de Hidalgo",
  "Huehuetoca","Hueypoxtla","Huixquilucan de Degollado","Isidro Fabela",
  "Ixtapaluca","Ixtapan de la Sal","Ixtapan del Oro","Ixtlahuaca de Rayon",
  "Xalatlaco","Jaltenco","Jilotepec de Molina Enriquez",
  "Santa Ana Jilotzingo","Jiquipilco","Jocotitlan","Joquicingo",
  "Juchitepec de Mariano Riva Palacios","Lerma de Villada","Malinalco",
  "Melchor Ocampo","Metepec","Mexicalcingo","San Bartolo Morelos",
  "Naucalpan de Juarez","Ciudad Nezahualcoyotl",
  "Nextlalpan de Felipe Sanchez Solis","Villa Nicolas Romero","Nopaltepec",
  "Ocoyoacac","Ocuilan de Arteaga","Oro de Hidalgo, El",
  "Otumba de Gomez Farias","Otzoloapan","Villa Cuauhtemoc",
  "Ozumba de Alzate","Papalotla","Reyes Acaquilpan, Los","Polotitlan",
  "Santa Maria Rayon","San Antonio la Isla","San Felipe del Progreso",
  "San Martin de las Piramides","San Mateo Atenco","San Simon de Guerrero",
  "Nuevo Santo Tomas de los Platanos","Soyaniquilpan",
  "Sultepec de Pedro Ascencio de Alquisiras","Tecamac de Felipe Villanueva",
  "Tejupilco de Hidalgo","Temamatla","Temascalapa","Temascalcingo",
  "Temascaltepec de Gonzalez","Temoaya","Tenancingo","Tenango de Tepopula",
  "Tenango de Arista","Teoloyucan","Teotihuacan de Arista","Tepetlaoxtoc",
  "Tepetlixpa","Tepotzotlan","Santiago Tequixquiac","Texcaltitlan",
  "San Mateo Texcalyacac","Texcoco de Mora","Tezoyuca",
  "Tianguistenco de Galeana","Timilpan","Tlalmanalco","Tlalnepantla",
  "Tlatlaya","Toluca de Lerdo","Tonatico","Santa Maria Tultepec",
  "Tultitlan de Mariano Escobedo","Valle de Bravo","Villa de Allende",
  "Villa del Carbon","Villa Guerrero","Villa Victoria",
  "Xonacatlan de Vicencio","Zacazonapan","Zacualpan","Zinacantepec",
  "Zumpahuacan","Zumpango de Ocampo","Cuautitlan Izcalli","Xico"
)

# Row 118 (Zinacantepec) corrected to 125715: the raw scan read 12715, which
# left the column sum short of the printed total (13083359) by exactly 113000
# -- strongly suggesting a dropped digit. Verify against the source PDF if
# exact precision matters.
poblacion <- c(
  58329,61181,38856,15586,110550,8823,21047,30121,45258,23718,34393,8134,
  467262,76639,25930,20485,5941,35166,28700,252270,35040,10220,35289,75831,
  222201,22628,5727,19559,77506,17977,490245,27940,1620303,7880,38393,
  33315,193156,8161,293160,30471,6421,115548,19196,31608,68080,15075,56566,
  51947,10723,18964,99714,21760,37724,194265,9217,26856,857511,1224924,
  19755,269393,7448,49615,25950,30396,29078,5209,57534,23556,3469,213045,
  11056,8996,10320,177330,19689,59601,5495,8573,9956,27528,172410,94934,
  8840,29234,61929,31114,69186,77456,8457,65147,66486,44556,22687,16871,
  62247,24039,16338,4006,203681,18734,57940,14505,42450,720755,36023,
  665617,11487,93364,432411,57370,39977,37914,50766,73855,41255,3798,
  16093,125715,15360,99781,452976,323113
)

clave <- sprintf("%03d", 1:length(municipio))

stopifnot(length(municipio) == length(cabecera), length(municipio) == length(poblacion))

df <- data.frame(
  `CLAVE MUNICIPAL` = clave,
  MUNICIPIO = municipio,
  `CABECERA MUNICIPAL` = cabecera,
  POBLACION = poblacion,
  check.names = FALSE
)

total_row <- data.frame(
  `CLAVE MUNICIPAL` = "",
  MUNICIPIO = "Total",
  `CABECERA MUNICIPAL` = "",
  POBLACION = 13083359,
  check.names = FALSE
)
df <- rbind(df, total_row)

wb <- createWorkbook()
addWorksheet(wb, "Division Municipal")
writeData(wb, 1, df, headerStyle = createStyle(textDecoration = "bold"))
setColWidths(wb, 1, cols = 1:4, widths = c(14, 28, 32, 12))
saveWorkbook(wb, "CabecerasMunicipales_digitized.xlsx", overwrite = TRUE)

cat("Wrote", nrow(df), "rows (", nrow(df) - 1, "municipios + total) to CabecerasMunicipales_digitized.xlsx\n")
cat("Sum of POBLACION (municipios only):", sum(poblacion), "vs printed total 13083359 -> diff:", 13083359 - sum(poblacion), "\n")
