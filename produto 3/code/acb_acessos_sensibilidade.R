# ============================================================================
# ACB FUST / BNDES — ACESSO À BANDA LARGA - ANÁLISE DE SENSIBILIDADE
#
#   1  CASO BASE ...... 1.01 a 1.06 (premissas, benefício, resumo benef,
#                                    custo, resumo custo, resultado)
#   2  TAXA AGREGADA ... 2.01 a 2.04 (muda o custo: regenera 04, 05, 06)
#        Desembolso total + juros médio e o comparativo consolidado.
#        Taxa agregada vinda da base de operações (apoio direto, tipo TR):
#        3 estatísticas (média, mediana, média ponderada) × 2 situações
#        (valor informado / ajustado pela TR). Principal = Média, informado.
#   3  ADICIONALIDADE .. 3.01 a 3.09 (muda o benefício: regenera 02, 03, 06)
#   4  ARPU 2025 ....... 4.01 a 4.03 (muda o benefício: regenera 02, 03, 06)
#   5  TAXA DE DESCONTO. 5.01        (comparativo por taxa, inclui TSD)
#   6  ELASTICIDADE .... 6.01 a 6.04 (passo a passo)
#   7  VALORES DE REVERSÃO 7.01 a 7.02 (passo a passo)
# Autoria: LEAP/BNDES
# ============================================================================

library(gt)
fmt_brl <- function(x) paste0("R$ ", formatC(x, format = "f", digits = 2, big.mark = ".", decimal.mark = ","))
f2 <- function(x) formatC(x, format = "f", digits = 2, decimal.mark = ",")
cor_cab <- "#2F5496"
estilo <- function(g) g |>
  opt_table_font(font = "Arial") |>
  tab_style(style = list(cell_fill(color = cor_cab), cell_text(color = "white", weight = "bold")),
            locations = cells_column_labels()) |>
  opt_row_striping()
dir.create("sensibilidade_acesso", showWarnings = FALSE)
# mostrar = TRUE imprime a tabela na tela (Viewer); em qualquer caso salva HTML e PNG.
# Política: só os resumos/consolidados aparecem na tela; todas as tabelas são salvas.
salvar <- function(g, nome, mostrar = FALSE) {
  if (mostrar) print(g)
  gtsave(g, file.path("sensibilidade_acesso", paste0(nome, ".html")))
  tryCatch(gtsave(g, file.path("sensibilidade_acesso", paste0(nome, ".png"))),
           error = function(e) message("PNG de '", nome, "' requer webshot2/chromote; HTML salvo."))
}

## ---------------------------------------------------------------------------
# PREMISSAS (CASO BASE) ####
## ---------------------------------------------------------------------------
horizonte <- 15; carencia <- 15; amortiz <- 66
acessos_2024 <- 40108; acessos_2025 <- 4975
arpu_mensal <- 90.52; arpu_anual <- arpu_mensal * 12; arpu_2025_alt <- 95.85
tx_dpmfi <- 0.1104; tx_ntnb <- 0.0628; rg24 <- 0.0628; rg25 <- 0.0723
tranches <- data.frame(
  Safra = c("2024","2024","2024","2025","2025"), Faixa = c("Até 3%","3% a 7%","7% a 10%","Até 3%","3% a 7%"),
  Desembolso = c(316.6e6, 25.1e6, 8.0e6, 298.3e6, 15.9e6), TaxaFUST = c(0.0201,0.0512,0.0845,0.0262,0.0456),
  rg = c(rg24,rg24,rg24,rg25,rg25), defas = c(0,0,0,1,1), stringsAsFactors = FALSE)
agg_safra <- function(s, rg, defas) { f <- tranches[tranches$Safra == s, ]
  data.frame(Safra = s, Faixa = "Total (ponderado)", Desembolso = sum(f$Desembolso),
             TaxaFUST = sum(f$Desembolso*f$TaxaFUST)/sum(f$Desembolso), rg = rg, defas = defas, stringsAsFactors = FALSE) }
tr_base <- tranches[c(1,4), ]

## ---------------------------------------------------------------------------
# FUNÇÕES DE CÁLCULO E DE TABELA ####
## ---------------------------------------------------------------------------
fluxo_tr <- function(desemb, rg, txfust, defas) {
  sm <- (1 + (rg - txfust))^(1/12) - 1; imn <- (1+tx_ntnb)^(1/12)-1; imd <- (1+tx_dpmfi)^(1/12)-1
  n <- carencia + amortiz; amt <- c(rep(0,carencia), rep(desemb/amortiz, amortiz))
  sd <- numeric(n); sd[1] <- desemb; for (k in 2:n) sd[k] <- sd[k-1] - amt[k-1]; sub <- sm*sd
  data.frame(Mes = 1:n, Amortizacao = amt, Saldo_Devedor = sd, Spread_mensal = sm, Subsidio = sub,
             VP_1104 = sub/(1+imd)^(1:n)/(1+tx_dpmfi)^defas, VP_628 = sub/(1+imn)^(1:n)/(1+tx_ntnb)^defas)
}
# VP do benefício e do custo a QUALQUER taxa (para taxa de desconto e elasticidade)
vp_benef <- function(adic, a24, a25, mult, taxa) {
  anos <- 2024:(2024+horizonte); t <- anos-2024
  b24 <- acessos_2024*mult*a24*12*adic; b25 <- acessos_2025*mult*a25*12*adic
  sum((ifelse(anos>=2024 & anos<=2038, b24, 0) + ifelse(anos>=2025 & anos<=2039, b25, 0))/(1+taxa)^t)
}
vp_custo <- function(trdf, taxa) { im <- (1+taxa)^(1/12)-1
  sum(sapply(seq_len(nrow(trdf)), function(i) { r <- trdf[i,]; sm <- (1+(r$rg-r$TaxaFUST))^(1/12)-1
    n <- carencia+amortiz; amt <- c(rep(0,carencia), rep(r$Desembolso/amortiz, amortiz))
    sd <- numeric(n); sd[1] <- r$Desembolso; for (k in 2:n) sd[k] <- sd[k-1]-amt[k-1]
    sum(sm*sd/(1+im)^(1:n)/(1+taxa)^r$defas) })) }

gt_02_beneficio <- function(adic, a24, a25, arquivo, nota = NULL) {
  anos <- 2024:(2024+horizonte); t <- anos-2024
  ba24 <- acessos_2024*a24*12*adic; ba25 <- acessos_2025*a25*12*adic
  b24 <- ifelse(anos>=2024 & anos<=2038, ba24, 0); b25 <- ifelse(anos>=2025 & anos<=2039, ba25, 0)
  d <- data.frame(Ano=anos, t=t, Benef_2024=b24, Benef_2025=b25, Benef_total=b24+b25,
    VP_2024_1104=b24/(1+tx_dpmfi)^t, VP_2025_1104=b25/(1+tx_dpmfi)^t,
    VP_2024_628=b24/(1+tx_ntnb)^t, VP_2025_628=b25/(1+tx_ntnb)^t)
  g <- gt(d) |> cols_label(Ano="Ano", t="t", Benef_2024="Benefício 2024", Benef_2025="Benefício 2025",
    Benef_total="Benefício total", VP_2024_1104="VP 2024 (11,04%)", VP_2025_1104="VP 2025 (11,04%)",
    VP_2024_628="VP 2024 (6,28%)", VP_2025_628="VP 2025 (6,28%)") |>
    fmt_currency(columns=c(Benef_2024,Benef_2025,Benef_total,VP_2024_1104,VP_2025_1104,VP_2024_628,VP_2025_628),
                 currency="BRL", sep_mark=".", dec_mark=",") |>
    tab_header(title="Fluxo do benefício - acesso (ano a ano)")
  if (!is.null(nota)) g <- g |> tab_source_note(nota)
  g <- estilo(g); salvar(g, arquivo, mostrar = FALSE)
}
gt_03_resumo_benef <- function(adic, a24, a25, arquivo, mostrar = FALSE) {
  anos <- 2024:(2024+horizonte); t <- anos-2024
  ba24 <- acessos_2024*a24*12*adic; ba25 <- acessos_2025*a25*12*adic
  vp <- function(b,ini,fim,taxa) sum(ifelse(anos>=ini & anos<=fim, b, 0)/(1+taxa)^t)
  v24n<-vp(ba24,2024,2038,tx_ntnb); v25n<-vp(ba25,2025,2039,tx_ntnb)
  v24d<-vp(ba24,2024,2038,tx_dpmfi); v25d<-vp(ba25,2025,2039,tx_dpmfi)
  d <- data.frame(Safra=c("2024","2025","TOTAL"), Acessos=c(acessos_2024,acessos_2025,acessos_2024+acessos_2025),
    Benef_anual=c(ba24,ba25,ba24+ba25), VP_1104=c(v24d,v25d,v24d+v25d), VP_628=c(v24n,v25n,v24n+v25n))
  g <- gt(d) |> cols_label(Acessos="Nº de acessos", Benef_anual="Benefício anual", VP_1104="VP (11,04%)", VP_628="VP (6,28%)") |>
    fmt_number(columns=Acessos, sep_mark=".", decimals=0) |>
    fmt_currency(columns=c(Benef_anual,VP_1104,VP_628), currency="BRL", sep_mark=".", dec_mark=",") |>
    tab_style(style=cell_text(weight="bold"), locations=cells_body(rows=Safra=="TOTAL")) |>
    tab_header(title="Resumo - Valor Presente dos Benefícios") |> estilo()
  salvar(g, arquivo, mostrar = mostrar); c(VPBT_628=v24n+v25n, VPBT_1104=v24d+v25d)
}
gt_04_custo <- function(trdf, arquivo, nota = NULL) {
  multi <- any(table(trdf$Safra) > 1)
  fl <- do.call(rbind, lapply(seq_len(nrow(trdf)), function(i) { r <- trdf[i,]
    grp <- if (multi) paste0(r$Safra, " · ", r$Faixa) else r$Safra
    cbind(Grupo=grp, fluxo_tr(r$Desembolso, r$rg, r$TaxaFUST, r$defas)) }))
  g <- gt(fl, groupname_col="Grupo") |> cols_label(Mes="Mês", Amortizacao="Amortização", Saldo_Devedor="Saldo devedor",
    Spread_mensal="Spread (a.m.)", Subsidio="Subsídio mensal", VP_1104="VP (11,04%)", VP_628="VP (6,28%)") |>
    fmt_currency(columns=c(Amortizacao,Saldo_Devedor,Subsidio,VP_1104,VP_628), currency="BRL", sep_mark=".", dec_mark=",") |>
    fmt_number(columns=Spread_mensal, decimals=6, dec_mark=",") |>
    tab_header(title="Fluxo mensal do custo - subsídio implícito (SAC)")
  if (!is.null(nota)) g <- g |> tab_source_note(nota)
  g <- estilo(g); salvar(g, arquivo, mostrar = FALSE)
}
gt_05_resumo_custos <- function(trdf, arquivo, mostrar = FALSE) {
  d <- do.call(rbind, lapply(seq_len(nrow(trdf)), function(i) { r <- trdf[i,]; fl <- fluxo_tr(r$Desembolso,r$rg,r$TaxaFUST,r$defas)
    data.frame(Safra=r$Safra, Faixa=r$Faixa, Desembolso=r$Desembolso, TaxaFUST=r$TaxaFUST, Spread=r$rg-r$TaxaFUST,
      Subsidio_nom=sum(fl$Subsidio), VP_1104=sum(fl$VP_1104), VP_628=sum(fl$VP_628), stringsAsFactors=FALSE) }))
  tot <- data.frame(Safra="TOTAL", Faixa="VPCT", Desembolso=sum(d$Desembolso), TaxaFUST=NA, Spread=NA,
    Subsidio_nom=sum(d$Subsidio_nom), VP_1104=sum(d$VP_1104), VP_628=sum(d$VP_628))
  g <- gt(rbind(d,tot)) |> cols_label(Faixa="Faixa", Desembolso="Valor desembolsado", TaxaFUST="Taxa FUST (média)",
    Spread="Spread anual", Subsidio_nom="Subsídio nominal", VP_1104="VP (11,04%)", VP_628="VP (6,28%)") |>
    fmt_currency(columns=c(Desembolso,Subsidio_nom,VP_1104,VP_628), currency="BRL", sep_mark=".", dec_mark=",") |>
    fmt_percent(columns=c(TaxaFUST,Spread), decimals=2, sep_mark=".", dec_mark=",") |>
    sub_missing(columns=c(TaxaFUST,Spread), missing_text="–") |>
    tab_style(style=cell_text(weight="bold"), locations=cells_body(rows=Safra=="TOTAL")) |>
    tab_header(title="Resumo - Valor Presente dos Custos (subsídio implícito)") |> estilo()
  salvar(g, arquivo, mostrar = mostrar); c(VPCT_628=sum(d$VP_628), VPCT_1104=sum(d$VP_1104))
}
gt_06_resultado <- function(vpbt628, vpct628, vpbt1104, vpct1104, arquivo, subt = NULL, mostrar = TRUE) {
  d <- data.frame(Indicador=c("VP dos benefícios (VPBT)","VP dos custos (VPCT)","VPL (benefício - custo)","RCB (benefício / custo)"),
    C628=c(fmt_brl(vpbt628),fmt_brl(vpct628),fmt_brl(vpbt628-vpct628),f2(vpbt628/vpct628)),
    C1104=c(fmt_brl(vpbt1104),fmt_brl(vpct1104),fmt_brl(vpbt1104-vpct1104),f2(vpbt1104/vpct1104)), stringsAsFactors=FALSE)
  g <- gt(d) |> cols_label(Indicador="", C628="Cenário 6,28% (NTN-B)", C1104="Cenário 11,04% (DPMFi)") |>
    tab_style(style=cell_text(weight="bold"), locations=cells_body(rows=Indicador %in% c("VPL (benefício - custo)","RCB (benefício / custo)"))) |>
    tab_header(title="Resultado da Análise Custo-Benefício - Acesso", subtitle=subt) |>
    tab_source_note("Benefício = nº de acessos × ARPU anual (fluxo nivelado, 15 anos). Custo = subsídio implícito do crédito (SAC). Data focal: 2024.") |> estilo()
  salvar(g, arquivo, mostrar = mostrar)
}
# Resumo consolidado de um bloco (vários cenários lado a lado, duas taxas)
# df deve ter colunas: Cenario, VPBT628, VPCT628, VPBT1104, VPCT1104
gt_resumo_bloco <- function(df, titulo, arquivo, subt = NULL, col1 = "Cenário") {
  df$VPL628  <- df$VPBT628  - df$VPCT628;  df$RCB628  <- df$VPBT628  / df$VPCT628
  df$VPL1104 <- df$VPBT1104 - df$VPCT1104; df$RCB1104 <- df$VPBT1104 / df$VPCT1104
  df <- df[, c("Cenario","VPBT628","VPCT628","VPL628","RCB628","VPBT1104","VPCT1104","VPL1104","RCB1104")]
  g <- gt(df) |>
    cols_label(Cenario=col1, VPBT628="VPBT", VPCT628="VPCT", VPL628="VPL", RCB628="RCB",
               VPBT1104="VPBT", VPCT1104="VPCT", VPL1104="VPL", RCB1104="RCB") |>
    tab_spanner(label="Taxa 6,28% (NTN-B)",  columns=c(VPBT628,VPCT628,VPL628,RCB628)) |>
    tab_spanner(label="Taxa 11,04% (DPMFi)", columns=c(VPBT1104,VPCT1104,VPL1104,RCB1104)) |>
    fmt_currency(columns=c(VPBT628,VPCT628,VPL628,VPBT1104,VPCT1104,VPL1104), currency="BRL", sep_mark=".", dec_mark=",") |>
    fmt_number(columns=c(RCB628,RCB1104), decimals=2, dec_mark=",") |>
    tab_style(style=cell_text(weight="bold"), locations=cells_body(rows=1)) |>
    tab_header(title=titulo, subtitle=subt) |> estilo()
  salvar(g, arquivo, mostrar = TRUE)
}

## ===========================================================================
# 1 · CASO BASE (1.01 a 1.06) ####
## ===========================================================================
tab01 <- data.frame(
  Parametro = c("Data focal","ARPU mensal (PPP)","ARPU anual","Horizonte","Nº de acessos - safra 2024",
                "Nº de acessos - safra 2025","Fator de adicionalidade","Taxa 1 - DPMFi","Taxa 2 - NTN-B"),
  Valor = c("2024", fmt_brl(arpu_mensal), fmt_brl(arpu_anual), "15 anos", "40.108", "4.975", "1,00", "11,04% a.a.", "6,28% a.a."),
  Fonte = c("Termo de Referência","Anatel - Panorama PPPs 4T2024","Cálculo","European Commission (2014)",
            "QR FUST / Anatel","QR FUST / Anatel","A estimar (contrafactual)","Tesouro - dez/2024","Tesouro - dez/2024"),
  stringsAsFactors = FALSE)
g01 <- gt(tab01) |> cols_label(Parametro="Parâmetro", Valor="Valor", Fonte="Fonte") |>
  tab_header(title="Premissas metodológicas - Acesso (ARPU, piso)") |> estilo()
salvar(g01, "1.01_premissas", mostrar = TRUE)
gt_02_beneficio(1, arpu_mensal, arpu_mensal, "1.02_beneficio")
VPBT_base <- gt_03_resumo_benef(1, arpu_mensal, arpu_mensal, "1.03_resumo_beneficios", mostrar = TRUE)
gt_04_custo(tr_base, "1.04_custo")
VPCT_base <- gt_05_resumo_custos(tr_base, "1.05_resumo_custos", mostrar = TRUE)
gt_06_resultado(VPBT_base["VPBT_628"], VPCT_base["VPCT_628"], VPBT_base["VPBT_1104"], VPCT_base["VPCT_1104"], "1.06_resultado")

## ===========================================================================
# 2 · FAIXA DE JUROS / TAXA AGREGADA (2.01 a 2.04) — regenera 04, 05, 06 ####
## ===========================================================================
# Desembolso total por safra (soma das faixas do apoio direto; mantido)
des24 <- sum(tranches$Desembolso[tranches$Safra=="2024"])   # R$ 349,7 mi
des25 <- sum(tranches$Desembolso[tranches$Safra=="2025"])   # R$ 314,2 mi
tr_agreg <- function(tf24, tf25) data.frame(
  Safra=c("2024","2025"), Faixa=c("Total (desembolso agregado)","Total (desembolso agregado)"),
  Desembolso=c(des24,des25), TaxaFUST=c(tf24,tf25), rg=c(rg24,rg25), defas=c(0,1), stringsAsFactors=FALSE)

# Taxa agregada da BASE DE OPERAÇÕES (apoio direto, tipo de taxa TR), por safra.
# Três estatísticas × duas situações (valor informado / valor ajustado pela TR).
# Fonte: apuração por operação da base (print). Substitui a média ponderada das
# faixas usada antes, que estava incorreta.
tx_agreg <- list(
  list(id="med_inf", rot="Média · valor informado",           tf24=0.027610, tf25=0.028890),
  list(id="mdn_inf", rot="Mediana · valor informado",          tf24=0.027000, tf25=0.027000),
  list(id="pnd_inf", rot="Média ponderada · valor informado",  tf24=0.022295, tf25=0.025529),
  list(id="med_tr",  rot="Média · ajustado pela TR",           tf24=0.035751, tf25=0.048628),
  list(id="mdn_tr",  rot="Mediana · ajustado pela TR",         tf24=0.035142, tf25=0.046738),
  list(id="pnd_tr",  rot="Média ponderada · ajustado pela TR", tf24=0.030437, tf25=0.045267))

# --- 2.01 a 2.03: Desembolso total + juros médio (Média, valor informado) = agregado principal ---
# (Removido o cenário "todas as faixas / total real"; não é mais considerado.)
tr_princ <- tr_agreg(0.027610, 0.028890)
gt_04_custo(tr_princ, "2.01_juros_agreg_custo",
            nota="Desembolso total por safra (R$ 349,7 mi / R$ 314,2 mi) à taxa FUST média, valor informado: 2,7610% (2024) e 2,8890% (2025). Fonte: base de operações.")
v_agreg <- gt_05_resumo_custos(tr_princ, "2.02_juros_agreg_resumo_custos")
gt_06_resultado(VPBT_base["VPBT_628"], v_agreg["VPCT_628"], VPBT_base["VPBT_1104"], v_agreg["VPCT_1104"],
                "2.03_juros_agreg_resultado", subt="Desembolso total + juros médio (Média, valor informado) — benefício fixo no base", mostrar = FALSE)

# --- 2.04: Resumo consolidado — caso base e as seis variantes da taxa agregada ---
res_juros <- data.frame(Cenario="Caso base (só faixa até 3%)", VPBT628=VPBT_base["VPBT_628"], VPCT628=VPCT_base["VPCT_628"],
             VPBT1104=VPBT_base["VPBT_1104"], VPCT1104=VPCT_base["VPCT_1104"], row.names=NULL)
for (ta in tx_agreg) {
  trv <- tr_agreg(ta$tf24, ta$tf25)
  res_juros <- rbind(res_juros, data.frame(Cenario=ta$rot,
    VPBT628=VPBT_base["VPBT_628"], VPCT628=vp_custo(trv, tx_ntnb),
    VPBT1104=VPBT_base["VPBT_1104"], VPCT1104=vp_custo(trv, tx_dpmfi), row.names=NULL))
}
gt_resumo_bloco(res_juros, "2.04 · Resumo - taxa agregada (base de operações, apoio direto)", "2.04_juros_resumo",
                subt="Benefício fixo no caso base; muda só o custo. Taxa por safra em 3 estatísticas × 2 situações (informado / ajustado pela TR).",
                col1="Cenário de custo (taxa agregada)")

## ===========================================================================
# 3 · ADICIONALIDADE (3.01 a 3.09) — regenera 02, 03, 06 ####
## ===========================================================================
cen_adic <- list(list(id="075", a=0.75), list(id="050", a=0.50), list(id="025", a=0.25))
res_adic <- data.frame(Cenario="Adicionalidade 1,00 (base)", VPBT628=VPBT_base["VPBT_628"], VPCT628=VPCT_base["VPCT_628"],
                       VPBT1104=VPBT_base["VPBT_1104"], VPCT1104=VPCT_base["VPCT_1104"], row.names=NULL)
k <- 1
for (ca in cen_adic) {
  rot <- f2(ca$a); nota <- paste0("Adicionalidade = ", rot, ": o benefício de cada safra é multiplicado por ", rot, "; o custo não muda.")
  n02 <- sprintf("3.%02d_adic_%s_beneficio", k, ca$id)
  n03 <- sprintf("3.%02d_adic_%s_resumo_beneficios", k+1, ca$id)
  n06 <- sprintf("3.%02d_adic_%s_resultado", k+2, ca$id)
  gt_02_beneficio(ca$a, arpu_mensal, arpu_mensal, n02, nota=nota)
  v <- gt_03_resumo_benef(ca$a, arpu_mensal, arpu_mensal, n03)
  gt_06_resultado(v["VPBT_628"], VPCT_base["VPCT_628"], v["VPBT_1104"], VPCT_base["VPCT_1104"], n06,
                  subt=paste0("Adicionalidade = ", rot, " (custo fixo no base)"), mostrar = FALSE)
  res_adic <- rbind(res_adic, data.frame(Cenario=paste0("Adicionalidade ", rot), VPBT628=v["VPBT_628"], VPCT628=VPCT_base["VPCT_628"],
                        VPBT1104=v["VPBT_1104"], VPCT1104=VPCT_base["VPCT_1104"], row.names=NULL))
  k <- k + 3
}
gt_resumo_bloco(res_adic, "3.10 · Resumo - sensibilidade à adicionalidade", "3.10_adic_resumo",
                subt="Custo (VPCT) fixo no caso base; muda apenas o benefício", col1="Adicionalidade")

## ===========================================================================
# 4 · ARPU 2025 = 95,85 (4.01 a 4.03) — regenera 02, 03, 06 ####
## ===========================================================================
nota_arpu <- "ARPU da safra 2025 = R$ 95,85 (2024 mantém 90,52); o custo não muda."
gt_02_beneficio(1, arpu_mensal, arpu_2025_alt, "4.01_arpu95_beneficio", nota=nota_arpu)
v_arpu <- gt_03_resumo_benef(1, arpu_mensal, arpu_2025_alt, "4.02_arpu95_resumo_beneficios")
gt_06_resultado(v_arpu["VPBT_628"], VPCT_base["VPCT_628"], v_arpu["VPBT_1104"], VPCT_base["VPCT_1104"],
                "4.03_arpu95_resultado", subt="ARPU 2025 = 95,85 (custo fixo no base)", mostrar = FALSE)
res_arpu <- rbind(
  data.frame(Cenario="ARPU 90,52 (base)", VPBT628=VPBT_base["VPBT_628"], VPCT628=VPCT_base["VPCT_628"],
             VPBT1104=VPBT_base["VPBT_1104"], VPCT1104=VPCT_base["VPCT_1104"], row.names=NULL),
  data.frame(Cenario="ARPU 2025 = 95,85", VPBT628=v_arpu["VPBT_628"], VPCT628=VPCT_base["VPCT_628"],
             VPBT1104=v_arpu["VPBT_1104"], VPCT1104=VPCT_base["VPCT_1104"], row.names=NULL))
gt_resumo_bloco(res_arpu, "4.04 · Resumo - sensibilidade ao ARPU", "4.04_arpu_resumo",
                subt="Custo (VPCT) fixo no caso base; muda apenas o benefício", col1="Cenário de ARPU")

## ===========================================================================
# 5 · TAXA DE DESCONTO (5.01) — comparativo por taxa, inclui a TSD ####
## ===========================================================================
taxas <- c(0.0571, 0.0628, 0.085, 0.1104, 0.1123, 0.1144)
rotx  <- c("5,71% (TSD mín., Brasil)","6,28% (NTN-B real)","8,50% (TSD central, Brasil)","11,04% (DPMFi)","11,23% (NTN-B nominal)","11,44% (TSD máx., Brasil)")
tab5 <- do.call(rbind, Map(function(tx, rr) {
  B <- vp_benef(1, arpu_mensal, arpu_mensal, 1, tx); C <- vp_custo(tr_base, tx)
  data.frame(Taxa=rr, VPBT=B, VPCT=C, VPL=B-C, RCB=B/C) }, taxas, rotx))
g5 <- gt(tab5) |> cols_label(Taxa="Taxa de desconto", VPBT="VPBT", VPCT="VPCT", VPL="VPL", RCB="RCB") |>
  fmt_currency(columns=c(VPBT,VPCT,VPL), currency="BRL", sep_mark=".", dec_mark=",") |>
  fmt_number(columns=RCB, decimals=2, dec_mark=",") |>
  tab_header(title="Sensibilidade à taxa de desconto", subtitle="Inclui a Taxa Social de Desconto do Brasil (8,5% central; faixa 5,71%-11,44%)") |>
  tab_source_note("TSD: Nota Técnica SEI nº 19911/2020/ME (SDI/Ministério da Economia).") |> estilo()
salvar(g5, "5.01_taxa_desconto", mostrar = TRUE)

## ===========================================================================
# 6 · ELASTICIDADE (6.01 a 6.04) — passo a passo ####
## ===========================================================================
VPL_b628 <- vp_benef(1,arpu_mensal,arpu_mensal,1,tx_ntnb) - vp_custo(tr_base,tx_ntnb)
VPL_b1104 <- vp_benef(1,arpu_mensal,arpu_mensal,1,tx_dpmfi) - vp_custo(tr_base,tx_dpmfi)
# 6.01 ponto de partida
g601 <- gt(data.frame(Indicador=c("VPBT","VPCT","VPL"),
    C628=c(fmt_brl(VPBT_base["VPBT_628"]),fmt_brl(VPCT_base["VPCT_628"]),fmt_brl(VPL_b628)),
    C1104=c(fmt_brl(VPBT_base["VPBT_1104"]),fmt_brl(VPCT_base["VPCT_1104"]),fmt_brl(VPL_b1104)))) |>
  cols_label(Indicador="", C628="6,28%", C1104="11,04%") |>
  tab_header(title="6.1 · Ponto de partida (VPL base de referência)") |> estilo()
salvar(g601, "6.01_elast_vpl_base", mostrar = FALSE)
# 6.02 perturbação de cada variável (+1%)
destot <- sum(tr_base$Desembolso)
g602 <- gt(data.frame(
  Variavel=c("ARPU mensal","Nº de acessos (total)","Adicionalidade","Desembolso (total)","Taxa FUST (2024/2025)"),
  Base=c("R$ 90,52","45.083","1,00","R$ 614,9 mi","2,01% / 2,62%"),
  Mais1=c("R$ 91,42","45.534","1,01","R$ 621,0 mi","2,03% / 2,65%"))) |>
  cols_label(Variavel="Variável", Base="Valor base", Mais1="Valor com +1%") |>
  tab_header(title="6.2 · Perturbação de cada variável em +1%") |> estilo()
salvar(g602, "6.02_elast_perturbacao", mostrar = FALSE)
# 6.03 VPL recalculado e elasticidade
el <- function(VPLp, VPLb) (VPLp/VPLb - 1)/0.01
tr_d <- tr_base; tr_d$Desembolso <- tr_d$Desembolso*1.01
tr_t <- tr_base; tr_t$TaxaFUST <- tr_t$TaxaFUST*1.01
vpl_p <- function(adic,a,mult,trd,taxa) vp_benef(adic,a,a,mult,taxa) - vp_custo(trd,taxa)
lin <- function(nome, p628, p1104) data.frame(Variavel=nome, VPLbase=VPL_b628, VPLmais1=p628,
  Elast628=el(p628,VPL_b628), Elast1104=el(p1104,VPL_b1104))
tab603 <- rbind(
  lin("ARPU",          vpl_p(1,arpu_mensal*1.01,1,tr_base,tx_ntnb),  vpl_p(1,arpu_mensal*1.01,1,tr_base,tx_dpmfi)),
  lin("Nº de acessos", vpl_p(1,arpu_mensal,1.01,tr_base,tx_ntnb),    vpl_p(1,arpu_mensal,1.01,tr_base,tx_dpmfi)),
  lin("Adicionalidade",vpl_p(1.01,arpu_mensal,1,tr_base,tx_ntnb),    vpl_p(1.01,arpu_mensal,1,tr_base,tx_dpmfi)),
  lin("Desembolso",    vpl_p(1,arpu_mensal,1,tr_d,tx_ntnb),          vpl_p(1,arpu_mensal,1,tr_d,tx_dpmfi)),
  lin("Taxa FUST",     vpl_p(1,arpu_mensal,1,tr_t,tx_ntnb),          vpl_p(1,arpu_mensal,1,tr_t,tx_dpmfi)))
g603 <- gt(tab603) |> cols_label(Variavel="Variável", VPLbase="VPL base (6,28%)", VPLmais1="VPL com +1% (6,28%)",
    Elast628="Elasticidade (6,28%)", Elast1104="Elasticidade (11,04%)") |>
  fmt_currency(columns=c(VPLbase,VPLmais1), currency="BRL", sep_mark=".", dec_mark=",") |>
  fmt_number(columns=c(Elast628,Elast1104), decimals=2, dec_mark=",") |>
  tab_header(title="6.3 · VPL recalculado com +1% e elasticidade") |> estilo()
salvar(g603, "6.03_elast_calculo", mostrar = FALSE)
# 6.04 variáveis críticas
tab604 <- tab603[, c("Variavel","Elast628","Elast1104")]
tab604$Critica <- ifelse(pmax(abs(tab604$Elast628), abs(tab604$Elast1104)) > 1, "Sim", "Não")
g604 <- gt(tab604) |> cols_label(Variavel="Variável", Elast628="Elasticidade (6,28%)", Elast1104="Elasticidade (11,04%)", Critica="Crítica?") |>
  fmt_number(columns=c(Elast628,Elast1104), decimals=2, dec_mark=",") |>
  tab_header(title="6.4 · Variáveis críticas", subtitle="Crítica quando |elasticidade| > 1 (EUROPEAN COMMISSION, 2014, seção 2.9.1, p. 67)") |> estilo()
salvar(g604, "6.04_elast_criticas", mostrar = TRUE)

## ===========================================================================
# 7 · VALORES DE REVERSÃO (7.01 a 7.02) — passo a passo ####
## ===========================================================================
RCB628 <- VPBT_base["VPBT_628"]/VPCT_base["VPCT_628"]; RCB1104 <- VPBT_base["VPBT_1104"]/VPCT_base["VPCT_1104"]
# 7.01 indicadores base
g701 <- gt(data.frame(Indicador=c("VPBT","VPCT","VPL","RCB"),
    C628=c(fmt_brl(VPBT_base["VPBT_628"]),fmt_brl(VPCT_base["VPCT_628"]),fmt_brl(VPL_b628),f2(RCB628)),
    C1104=c(fmt_brl(VPBT_base["VPBT_1104"]),fmt_brl(VPCT_base["VPCT_1104"]),fmt_brl(VPL_b1104),f2(RCB1104)))) |>
  cols_label(Indicador="", C628="6,28%", C1104="11,04%") |>
  tab_header(title="7.1 · Ponto de partida (indicadores do caso base)") |> estilo()
salvar(g701, "7.01_reversao_base", mostrar = FALSE)
# 7.02 derivação dos limites
tab702 <- data.frame(
  Indicador=c("Adicionalidade de equilíbrio","Redução máxima do benefício","Aumento máximo do custo"),
  Formula=c("VPCT / VPBT = 1 / RCB","1 − 1/RCB","RCB − 1"),
  V628=c(1/RCB628, 1-1/RCB628, RCB628-1), V1104=c(1/RCB1104, 1-1/RCB1104, RCB1104-1), stringsAsFactors=FALSE)
g702 <- gt(tab702) |> cols_label(Indicador="Indicador (zera o VPL)", Formula="Fórmula", V628="6,28%", V1104="11,04%") |>
  fmt_percent(columns=c(V628,V1104), decimals=1, sep_mark=".", dec_mark=",") |>
  tab_header(title="7.2 · Derivação dos valores de reversão", subtitle="Limites em que o VPL chega a zero (EUROPEAN COMMISSION, 2014, p. 68)") |> estilo()
salvar(g702, "7.02_reversao_derivacao", mostrar = TRUE)

## ===========================================================================
# 8 · QUADRO-SÍNTESE GERAL (8.01) — elasticidade + criticidade + reversão ####
## ===========================================================================
acessos_tot <- acessos_2024 + acessos_2025
sint <- tab604  # Variavel, Elast628, Elast1104, Critica
sint$Lado <- c("Benefício","Benefício","Benefício","Custo","Custo")
sint$Reversao <- c(
  sprintf("ARPU cairia para R$ %s (%.1f%% do base)", f2(arpu_mensal/RCB628), 100/RCB628),
  sprintf("Acessos cairiam para %s (%.1f%% do base)", formatC(round(acessos_tot/RCB628), format="d", big.mark="."), 100/RCB628),
  sprintf("Adicionalidade cairia para %s", f2(1/RCB628)),
  sprintf("Custo subiria +%.0f%% sobre o base", 100*(RCB628-1)),
  "Taxa FUST teria de subir muito além do teto de 10%")
sint <- rbind(sint, data.frame(Variavel="Taxa de desconto", Elast628=NA, Elast1104=NA, Critica="Não",
  Lado="Ambos", Reversao="VPL positivo em todo o intervalo plausível (5,71% a 11,44%)"))
sint <- sint[, c("Variavel","Lado","Elast628","Elast1104","Critica","Reversao")]
g801 <- gt(sint) |>
  cols_label(Variavel="Variável", Lado="Lado", Elast628="Elasticidade (6,28%)",
             Elast1104="Elasticidade (11,04%)", Critica="Crítica?", Reversao="Valor de reversão (zera o VPL)") |>
  fmt_number(columns=c(Elast628,Elast1104), decimals=2, dec_mark=",") |>
  sub_missing(columns=c(Elast628,Elast1104), missing_text="–") |>
  tab_style(style=cell_text(weight="bold"), locations=cells_body(rows=Critica=="Sim")) |>
  tab_header(title="8.1 · Quadro-síntese da análise de sensibilidade - Acesso",
             subtitle="Elasticidade, criticidade (|elast.| > 1) e valor de reversão por variável") |>
  tab_source_note("Valores de reversão derivados na tabela 7.02. Critério de criticidade em EUROPEAN COMMISSION (2014, seção 2.9.1, p. 67).") |>
  estilo()
salvar(g801, "8.01_sintese_geral", mostrar = TRUE)

message("Tabelas salvas em: ", normalizePath("sensibilidade_acesso"))
# ============================================================================
# FIM
# ============================================================================
