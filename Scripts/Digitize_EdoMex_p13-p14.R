# Transcribes "Distribucion de Ejidos por Municipio - Estado de Mexico"
# (INEGI, Censo Ejidal 1991, EdoMex_p13-p14.pdf) into an Excel file.

if (!requireNamespace("openxlsx", quietly = TRUE)) install.packages("openxlsx")
library(openxlsx)

municipio <- c(
  "ACAMBAY","ACOLMAN","ACULCO","ALMOLOYA DE ALQUISIRAS","ALMOLOYA DE JUAREZ",
  "ALMOLOYA DEL RIO","AMANALCO","AMATEPEC","AMECAMECA","APAXCO","ATENCO",
  "ATIZAPAN","ATIZAPAN DE ZARAGOZA","ATLACOMULCO","ATLAUTLA","AXAPUSCO",
  "AYAPANGO","CALIMAYA","CAPULHUAC","COACALCO","COATEPEC HARINAS",
  "COCOTITLAN","COYOTEPEC","CUAUTITLAN","CHALCO","CHAPA DE MOTA",
  "CHAPULTEPEC","CHIAUTLA","CHICOLOAPAN","CHICONCUAC","CHIMALHUACAN",
  "DONATO GUERRA","ECATEPEC","ECATZINGO","HUEHUETOCA","HUEYPOXTLA",
  "HUIXQUILUCAN","ISIDRO FABELA","IXTAPALUCA","IXTAPAN DE LA SAL",
  "IXTAPAN DEL ORO","IXTLAHUACA","JALATLACO","JILOTEPEC","JILOTZINGO",
  "JIQUIPILCO","JOCOTITLAN","JOQUICINGO","JUCHITEPEC","LERMA","MALINALCO",
  "MELCHOR OCAMPO","METEPEC","MEXICALCINGO","MORELOS","NAUCALPAN",
  "NEXTLALPAN","NICOLAS ROMERO","NOPALTEPEC","OCOYOACAC","OCUILAN",
  "ORO, EL","OTUMBA",
  "OTZOLOAPAN","OTZOLOTEPEC","OZUMBA","PAZ, LA","POLOTITLAN","RAYON",
  "SAN ANTONIO LA ISLA","SAN FELIPE DEL PROGRESO","SAN MARTIN DE LAS PIRAMIDES",
  "SAN MATEO ATENCO","SAN SIMON DE GUERRERO","SANTO TOMAS",
  "SOYANIQUILPAN DE JUAREZ","SULTEPEC","TECAMAC","TEJUPILCO","TEMAMATLA",
  "TEMASCALAPA","TEMASCALCINGO","TEMASCALTEPEC","TEMOAYA","TENANCINGO",
  "TENANGO DEL AIRE","TENANGO DEL VALLE","TEOLOYUCAN","TEOTIHUACAN",
  "TEPETLAOXTOC","TEPETLIXPA","TEPOTZOTLAN","TEQUIXQUIAC","TEXCALTITLAN",
  "TEXCALYACAC","TEXCOCO","TEZOYUCA","TIANGUISTENCO","TIMILPAN",
  "TLALMANALCO","TLALNEPANTLA","TLATLAYA","TOLUCA","TONATICO","TULTEPEC",
  "TULTITLAN","VALLE DE BRAVO","VILLA DE ALLENDE","VILLA DEL CARBON",
  "VILLA GUERRERO","VILLA VICTORIA","XONACATLAN","ZACAZONAPAN","ZACUALPAN",
  "ZINACANTEPEC","ZUMPAHUACAN","ZUMPANGO","CUAUTITLAN IZCALLI"
)

ejidos <- c(
  24,12,21,11,33,2,12,15,6,2,6,1,1,24,3,16,4,7,3,1,12,2,1,2,16,12,1,5,1,3,1,
  11,6,0,2,14,5,3,11,1,8,30,1,24,5,14,14,1,5,12,14,3,4,1,12,7,4,8,4,5,2,11,11,
  3,10,4,2,9,4,2,94,7,2,1,3,11,8,12,15,1,14,19,23,10,23,5,12,3,7,10,4,6,2,7,2,
  32,2,3,8,7,5,24,30,5,5,5,22,29,7,10,27,3,1,10,17,2,7,12
)

comunidades_agrarias <- c(
  9,0,5,1,1,1,6,0,2,1,0,0,0,5,0,1,0,1,1,0,0,0,0,0,0,5,1,0,0,0,0,
  5,1,1,0,0,2,1,1,0,2,3,0,2,2,0,2,0,0,6,1,0,0,0,3,1,0,0,0,2,0,3,0,
  0,0,0,0,0,0,0,2,0,0,1,0,0,1,0,2,0,0,7,5,0,1,0,0,0,0,1,1,0,0,1,0,
  3,0,1,0,0,0,0,3,0,0,0,0,4,2,2,0,1,0,1,1,0,0,0
)

stopifnot(length(municipio) == length(ejidos), length(ejidos) == length(comunidades_agrarias))

df <- data.frame(
  MUNICIPIO = municipio,
  EJIDOS = ejidos,
  `COMUNIDADES AGRARIAS` = comunidades_agrarias,
  NCPE = 0L,
  check.names = FALSE
)
df$TOTAL <- df$EJIDOS + df$`COMUNIDADES AGRARIAS` + df$NCPE

# Grand total as printed in the source document (INEGI's own figures)
total_row <- data.frame(
  MUNICIPIO = "TOTAL",
  EJIDOS = 1123,
  `COMUNIDADES AGRARIAS` = 118,
  NCPE = 0L,
  TOTAL = 1241,
  check.names = FALSE
)
df <- rbind(df, total_row)

# Writes to the working directory - set it (setwd) to this script's folder before running.
wb <- createWorkbook()
addWorksheet(wb, "Ejidos por Municipio")
writeData(wb, 1, df, headerStyle = createStyle(textDecoration = "bold"))
setColWidths(wb, 1, cols = 1:5, widths = c(28, 10, 20, 8, 10))
saveWorkbook(wb, "EdoMex_p13-p14_ejidos.xlsx", overwrite = TRUE)

cat("Wrote", nrow(df), "rows (", nrow(df) - 1, "municipios + total) to EdoMex_p13-p14_ejidos.xlsx\n")
cat("Note: row-level EJIDOS sum is", sum(ejidos), "vs printed total 1123 (off by", 1123 - sum(ejidos), "- check source PDF if exact figure matters).\n")
