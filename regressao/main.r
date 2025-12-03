library(dplyr)
library(janitor)
library(psych)
library(xtable)

dados <- read.csv("dados/petrolina.csv",
    header = TRUE, sep = ";",
    check.names = FALSE,
    fileEncoding = "Latin1", dec = ","
)

dados <- dados |>
    clean_names() |>
    mutate(data = as.Date(data, format = "%Y/%m/%d")) |>
    mutate(mes = months(data), dia = weekdays(data))


# Prop NA por mes
dados |>
    select(mes, temperatura_do_ar_bulbo_seco_horaria_c) |>
    group_by(mes) |>
    summarise(prop = mean(is.na(temperatura_do_ar_bulbo_seco_horaria_c)))

# Prop NA por dia da semana
dados |>
    select(dia, temperatura_do_ar_bulbo_seco_horaria_c) |>
    group_by(dia) |>
    summarise(prop = mean(is.na(temperatura_do_ar_bulbo_seco_horaria_c)))

# Prop NA por hora
dados |>
    select(hora_utc, temperatura_do_ar_bulbo_seco_horaria_c) |>
    group_by(hora_utc) |>
    summarise(prop = mean(is.na(temperatura_do_ar_bulbo_seco_horaria_c))) |>
    print(n = 24)

# queremos apenas as rows que possuem valores da variavel resposta
dados <- dados |>
    clean_names() |>
    dplyr::select(c(1:4, 8:9, 16:19)) |>
    mutate(data = as.Date(data, format = "%Y/%m/%d")) |>
    filter(!is.na(temperatura_do_ar_bulbo_seco_horaria_c))


dados |>
    summarise(n = n())

# Proporçao de NA em todas as colunas
dados |>
    summarise(
        across(
            everything(),
            ~ mean(is.na(.x), na.rm = TRUE)
        )
    )


###### Inputação de dados #####
# média diária


dados |>
    filter(is.na(precipitacao_total_horario_mm)) |>
    group_by(data) |>
    summarise(n = n())

precip_na <- c(
    "2024-04-01",
    "2024-04-02",
    "2024-04-03",
    "2024-04-04"
)

dados |>
    filter(data %in% precip_na) |>
    group_by(data) |>
    summarise(media = mean(precipitacao_total_horario_mm, na.rm = TRUE))



# temp e umi:
# como em ambas as variaveis assumem valores em 22 das 24 horas de um dia, iremos imputar a media
# diaria das variaveis
#
# as variaveis nao possuem valores no dia 25/09 e dia 26/09, como o dia 26 é o ultimo dia do banco de dados, repetiremos a media do dia anterior
#
#
# temp

dados |>
    filter(is.na(temperatura_do_ponto_de_orvalho_c))

media_tmp_orvalho_25_09 <- dados |>
    filter(data == "2024-09-25") |>
    summarise(media = mean(temperatura_do_ponto_de_orvalho_c, na.rm = TRUE)) |>
    pull(media)

dados <- dados |>
    mutate(
        temperatura_do_ponto_de_orvalho_c = case_when(
            data == "2024-09-25" & is.na(temperatura_do_ponto_de_orvalho_c) ~ media_tmp_orvalho_25_09,
            data == "2024-09-26" & is.na(temperatura_do_ponto_de_orvalho_c) ~ media_tmp_orvalho_25_09,
            .default = temperatura_do_ponto_de_orvalho_c
        )
    )
#
#
#
# umi
media_umi_25_09 <- dados |>
    filter(data == "2024-09-25") |>
    summarise(media = mean(umidade_relativa_do_ar_horaria_percent, na.rm = TRUE)) |>
    pull(media)

dados <- dados |>
    mutate(umidade_relativa_do_ar_horaria_percent = case_when(
        data == "2024-09-25" & is.na(umidade_relativa_do_ar_horaria_percent) ~ media_umi_25_09,
        data == "2024-09-26" & is.na(umidade_relativa_do_ar_horaria_percent) ~ media_umi_25_09,
        .default = umidade_relativa_do_ar_horaria_percent
    ))


#
#
#
# precip
dados |>
    filter(is.na(precipitacao_total_horario_mm)) |>
    select(data)

# dia 31-03 precipitacao <- 0
# dia 01-04 precipitacao <- 0
# dia 04-04 precipitacao <- quase 0
# dia 05-04 precipitacao <- quase 0

dados <- dados |>
    mutate(precipitacao_total_horario_mm = if_else(is.na(precipitacao_total_horario_mm), 0, precipitacao_total_horario_mm))
######################################################


# Os dados finais devem possuir as médias das variáveis por dia
dados_final <- dados |>
    dplyr::select(!hora_utc) |>
    group_by(data) |>
    summarise(
        across(everything(), ~mean(.x))
    )

# queremos construir os vetores que possuem todas as datas de uma determinada estacao
verao <- seq(as.Date("2024-01-01"), as.Date("2024-03-19"), by = "day")
outono <- seq(as.Date("2024-03-20"), as.Date("2024-06-19"), by = "day")
inverno <- seq(as.Date("2024-06-20"), as.Date("2024-09-21"), by = "day")
primavera <- seq(as.Date("2024-09-22"), as.Date("2024-09-26"), by = "day")

dados_final <- dados_final |>
    mutate(estacao = case_when(
        data %in% verao ~ "verao",
        data %in% outono ~ "outono",
        data %in% inverno ~ "inverno",
        data %in% primavera ~ "primavera"
    )) |>
    mutate(estacao = as.factor(estacao))

dados_final <- dados_final |>
    dplyr::select(-1)

colnames(dados_final) <- c(
    "precip_tot",
    "press_atmo",
    "temp_ar_b_seco",
    "temp_p_orv",
    "umi_rela_ar",
    "vento_direc",
    "vento_raj_max",
    "vento_vel",
    "estacao"
)


##########################################################################################

# Análise Descritiva

dados_final$estacao <- as.factor(dados_final$estacao)

dados_final |>
    tabyl(estacao) |>
    adorn_percentages("col") |>
    adorn_pct_formatting() |>
    adorn_ns()

# Medida descritiva das variáveis numéricas
dados_final |>
    dplyr::select(!estacao) |>
    describe()

# Histogramas

dados_final |> ggplot(aes(x = precip_tot)) +
    geom_histogram(bins = 10, fill = "grey", col = "black") +
    ylab("Contagem") +
    xlab("Precipitação Total") +
    theme_bw() +
    png("an_est/regressao/relatorio/images/hist_precip_tot.png", width = 400, height = 400)
dev.off()


dados_final |> ggplot(aes(x = press_atmo)) +
    geom_histogram(bins = 10, fill = "grey", col = "black") +
    ylab("Contagem") +
    xlab("Pressão Atmosférica") +
    theme_bw() +
    png("an_est/regressao/relatorio/images/hist_press_atmo.png", width = 400, height = 400)
dev.off()


dados_final |> ggplot(aes(x = temp_ar_b_seco)) +
    geom_histogram(bins = 10, fill = "grey", col = "black") +
    ylab("Contagem") +
    xlab("Temperatura do Ar - Bulbo Seco") +
    theme_bw() +
    png("an_est/regressao/relatorio/images/hist_temp_ar_b_seco.png", width = 400, height = 400)
dev.off()

dados_final |> ggplot(aes(x = temp_p_orv)) +
    geom_histogram(bins = 10, fill = "grey", col = "black") +
    ylab("Contagem") +
    xlab("Temperatura do Ar - Ponto de Orvalho") +
    theme_bw() +
    png("an_est/regressao/relatorio/images/hist_temp_p_orv.png", width = 400, height = 400)
dev.off()

dados_final |> ggplot(aes(x = umi_rela_ar)) +
    geom_histogram(bins = 10, fill = "grey", col = "black") +
    ylab("Contagem") +
    xlab("Umidade Relativa do Ar") +
    theme_bw() +
    png("an_est/regressao/relatorio/images/hist_umi_rela_ar.png", width = 400, height = 400)
dev.off()


dados_final |> ggplot(aes(x = vento_direc)) +
    geom_histogram(bins = 10, fill = "grey", col = "black") +
    ylab("Contagem") +
    xlab("Vento, Direção") +
    theme_bw() +
    png("an_est/regressao/relatorio/images/hist_vento_direc.png", width = 400, height = 400)
dev.off()


dados_final |> ggplot(aes(x = vento_raj_max)) +
    geom_histogram(bins = 10, fill = "grey", col = "black") +
    ylab("Contagem") +
    xlab("Vento, Rajada Máxima") +
    theme_bw() +
    png("an_est/regressao/relatorio/images/hist_vento_raj_max.png", width = 400, height = 400)
dev.off()


dados_final |> ggplot(aes(x = vento_vel)) +
    geom_histogram(bins = 10, fill = "grey", col = "black") +
    ylab("Contagem") +
    xlab("Vento, Velocidade Média") +
    theme_bw() +
    png("an_est/regressao/relatorio/images/hist_vento_vel.png", width = 400, height = 400)
dev.off()

# Graficos de Dispersão

dados_final |> ggplot(aes(x = precip_tot, y = temp_ar_b_seco)) +
    geom_jitter() +
    ylab("Temperatura do Ar - Bulbo Seco") +
    xlab("Precipitação Total") +
    theme_bw() +
    png("an_est/regressao/relatorio/images/point_precip_tot.png", width = 400, height = 400)
dev.off()

dados_final |> ggplot(aes(x = press_atmo, y = temp_ar_b_seco)) +
    geom_jitter() +
    ylab("Temperatura do Ar - Bulbo Seco") +
    xlab("Pressão Atmosférica") +
    theme_bw() +
    png("an_est/regressao/relatorio/images/point_press_atmo.png", width = 400, height = 400)
dev.off()

dados_final |> ggplot(aes(x = temp_p_orv, y = temp_ar_b_seco)) +
    geom_jitter() +
    ylab("Temperatura do Ar - Bulbo Seco") +
    xlab("Temperatura no Ponto de Orvalho") +
    theme_bw() +
    png("an_est/regressao/relatorio/images/point_temp_p_orv.png", width = 400, height = 400)
dev.off()

dados_final |> ggplot(aes(x = umi_rela_ar, y = temp_ar_b_seco)) +
    geom_jitter() +
    ylab("Temperatura do Ar - Bulbo Seco") +
    xlab("Umidade Relativa do Ar") +
    theme_bw() +
    png("an_est/regressao/relatorio/images/point_umi_rela_ar.png", width = 400, height = 400)
dev.off()

dados_final |> ggplot(aes(x = vento_direc, y = temp_ar_b_seco)) +
    geom_jitter() +
    ylab("Temperatura do Ar - Bulbo Seco") +
    xlab("Vento, Direção") +
    theme_bw() +
    png("an_est/regressao/relatorio/images/point_vento_direc.png", width = 400, height = 400)
dev.off()

dados_final |> ggplot(aes(x = vento_raj_max, y = temp_ar_b_seco)) +
    geom_jitter() +
    ylab("Temperatura do Ar - Bulbo Seco") +
    xlab("Vento, Rajada Máxima") +
    theme_bw() +
    png("an_est/regressao/relatorio/images/point_vento_raj_max.png", width = 400, height = 400)
dev.off()

dados_final |> ggplot(aes(x = vento_vel, y = temp_ar_b_seco)) +
    geom_jitter() +
    ylab("Temperatura do Ar - Bulbo Seco") +
    xlab("Vento, Velocidade") +
    theme_bw() +
    png("an_est/regressao/relatorio/images/point_vento_vel.png", width = 400, height = 400)
dev.off()

# Boxplot
dados_final |> ggplot(aes(x = estacao, y = temp_ar_b_seco)) +
    geom_boxplot() +
    ylab("Temperatura do Ar - Bulbo Seco") +
    xlab("Estação") +
    theme_bw() +
    png("an_est/regressao/relatorio/images/box_estacao.png", width = 400, height = 400)
dev.off()

#
dados_final |>
    ggplot(aes(x = press_atmo, y = temp_ar_b_seco, shape = estacao)) +
    geom_jitter(size = 3) +
    scale_shape_manual(values = c(15, 10, 3, 19))


library(corrplot)
png("an_est/regressao/relatorio/images/corr_matrix.png", width = 500, height = 500)
corrplot(cor(dados_final[, -9]), method = "number",
         type = "upper", tl.col = "black", tl.srt = 45,
         sig.level = 0.05, insig = "blank")
dev.off()


#####################################################################
# Ajuste do modelo

mod1 <- lm(temp_ar_b_seco ~ ., data = dados_final)

# Transformação de Box-Cox
library(MASS)

b <- boxcox(mod1)
lambda <- b$x[which.max(b$y)]

mod1 <- lm((temp_ar_b_seco ^ lambda - 1) / lambda ~ ., data = dados_final)

mod1_step <- step(mod1, direction = "both")

summary(mod1_step)

vif(mod1_step) |> xtable()

mod1_simples <- lm((temp_ar_b_seco ^ lambda - 1) / lambda ~ . - (vento_direc + vento_raj_max),
                   data = dados_final)

summary(mod1_simples) |> xtable()
anova(mod1_simples, mod1_step)
# nao existe diferença significativa entre o mod1_simples e o mod_step
# logo escolhemos o mod1_simples por ser mais parcimonioso.

mod1 <- mod1_simples

# Verificando Suposições do Modelo

# Residuos normais
ks.test(resid(mod1), "pnorm")
# rejeitamos H0, ou seja, residuos não são normalmente distribuidos

# Homocedasticidade
library(lmtest)
bptest(mod1)
# rejeitamos H0, ou seja, o modelo é heterocedastico

# multicolinearidade
library(car)
vif(mod1)
# altissima multicolinearidade


mod2 <- lm((temp_ar_b_seco ^ lambda - 1) / lambda ~ . - (vento_vel + precip_tot + temp_p_orv + vento_direc + vento_raj_max), data = dados_final)

summary(mod2)

plot(mod2)

vif(mod2)


mod3 <- lm((temp_ar_b_seco ^ lambda - 1) / lambda ~ press_atmo * umi_rela_ar + estacao, data = dados_final)

summary(mod3)

anova(mod2, mod3)

# Verificando Suposições do Modelo

# Residuos normais
ks.test(resid(mod2), "pnorm") # rejeitamos H0, ou seja, residuos não são normalmente distribuidos
shapiro.test(resid(mod2))

# Homocedasticidade
bptest(mod2)
# nao rejeitamos H0, ou seja, o modelo é homocedastisco


# multicolinearidade
vif(mod2)
# não há indicios problemas com multicolinearidade

seq_along(resid(mod2))
# Residuos x Índices
residuos_indice <- data.frame(indices = seq_along(resid(mod2)), residuos = resid(mod2))
rotulo_residuos <- residuos_indice |>
    arrange(residuos) |>
    slice_head(n = 1)

residuos_indice |>
    ggplot(aes(x = indices, y = residuos)) +
    geom_jitter(size = 2) +
    geom_text(data = rotulo_residuos, aes(label = indices),
              vjust = -0.8, size = 4) +
    labs(x = "Índices",
         y = "Resíduos") +
    geom_hline(aes(yintercept = 0), linetype = "dashed") +
    theme_bw() +
    png("an_est/regressao/relatorio/images/resid_index.png", width = 400, height = 400)
dev.off()

# Residuos x Fitted

data.frame(residuos = resid(mod2), ajustados = fitted(mod2)) |>
    ggplot(aes(x = ajustados, y = residuos)) +
    geom_jitter(size = 2) +
    geom_hline(aes(yintercept = 0), linetype = "dashed") +
    xlim(c(15, 30)) +
    ylim(c(-1.2, 1.1)) +
    labs(x = "Valores Ajustados",
         y = "Resíduos") +
    theme_bw() +
    png("an_est/regressao/relatorio/images/resid_fitted.png", width = 400, height = 400)
dev.off()

# Residuos x Alavanca

dados_cook <- data.frame(
    dist_cook = cooks.distance(mod2),
    indices = seq_along(cooks.distance(mod2))
)

rotulos_cook <- dados_cook |>
    arrange(desc(dist_cook)) |>
    slice_head(n = 3)

dados_cook |>
    ggplot(aes(x = indices, y = dist_cook)) +
    geom_segment(aes(xend = indices, yend = 0)) +
    geom_text(data = rotulos_cook, aes(label = indices),
              vjust = -0.5, size = 4) +
    ylim(c(0, 0.52)) +
    labs(x = "Índices", y = "Distância de Cook") +
    geom_hline(aes(yintercept = 0.5), linetype = "dashed") +
    theme_bw() +
    png("an_est/regressao/relatorio/images/leverage.png", width = 400, height = 400)
dev.off()

# QQ-Plot
residuos_qqplot <- data.frame(indices = seq_along(rstandard(mod2)),
                              standard_res = rstandard(mod2))
residuos_qqplot |>
    ggplot(aes(sample = standard_res)) +
    stat_qq() +
    stat_qq_line() +
    ylim(c(-4.3, 2.5)) +
    geom_text(aes(x = -2.55, y = -3.9, label = 105), size = 3, alpha = 0.1) +
    labs(x = "Quantis da Normal (0, 1)",
         y = "Residuos Padronizados") +
    theme_bw() +
    png("an_est/regressao/relatorio/images/qq_plot.png", width = 400, height = 400)
dev.off()

glimpse(dados_final[105, ]) |> xtable()

mod3 <- lm((temp_ar_b_seco ^ lambda - 1) / lambda ~ . - (vento_vel + precip_tot + temp_p_orv + vento_direc + vento_raj_max),
    data = dados_final[-105, ]
)

summary(mod3)

plot(mod3)

vif(mod3)

AIC(mod3)

# Não se alterou a inferência, logo mantemos o outlier no banco de dados.
