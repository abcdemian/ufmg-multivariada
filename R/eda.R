# Análise Exploratória de Dados (EDA)

library(here)
library(tidyverse)
library(janitor) # clean_names()
library(skimr)
library(scales)
library(corrplot)
library(patchwork)

# Working directory no meu PC é C:/Users/grams/dddemian/ufmg-especializacao/multivariada/trabalho
here::i_am("R/eda.R")

# Download do CSV pelo script em R caso o CSV ainda não exista na pasta /trabalho/data/raw
if (!file.exists(here("data", "raw", "CC GENERAL.csv"))) {
  source(here("R", "download_data.R"))
}

# Carregar CSV
df <- read_csv(here("data", "raw", "CC GENERAL.csv"), show_col_types = FALSE) |>
  clean_names() |> # Padroniza o nome das colunas em snake_case
  mutate(cust_id = as.character(cust_id))

# Espiadinha no dataset
glimpse(df)

# Sumário do dataset
skim(df)

# Dataset com 8950 linhas e 11 colunas
# Cada linha é um credit card holder
# As variáveis tratam do comportamento do cliente

# Pensando na dimensão óbvia de risco de crédito:

# balance maior -> menor risco
# balance freq alto -> provavelmente usa em compras de menor valor, menor controle
# purchs -> alto ou baixo nao necessariamente é problema, depende do montante total comprometido (gasto + saldo)
# oneoff purch alto -> pode indicar fraude, analisar conjuntamente com outras variáveis
# installments purchs alto -> pode indicar renda "incompatível" com as compras, por si só acho que não importa muito
# cash adv -> não entendi bem, é um valor que o cliente deposita em sua conta?
# purch freq alto -> pode indicar um cliente com pouco controle de suas finanças, correlacionado *_frequency
# oneoff freq alto -> mesma coisa, correlacionado
# purch install freq -> idem
# cash adv freq -> correlacionado (inversamente?)
# cash adf trx -> contagem, correlacionado
# purch trx -> contagem, correlacionado
# credit limit alto -> indica uma boa saúde financeira (renda, bens, bom pagador) caso contrário o limite não seria alto (presume-se)
# payments alto -> bom pagador, mas depende do valor devido
# min payments -> não tenho certeza, acho que é o menor valor de fatura
# prcfullpayment alto -> bom pagador, mas parece não bater com outros valores
# tenure -> não afeta o risco, é a janela de meses (6 a 12) na qual o cliente foi observado e as variáveis calculadas

# Importante levar em conta que as variáveis são sempre calculadas na janela de tempo (tenure)
# então users com tenure 6 meses no geral terão valores menores que tenure 12 na maioria das variáveis!
# Na modelagem talvez faça sentido padronizar as variáveis levando isso em conta.

# Coisas estranhas: tem casos de zero valor gasto mas com frequencia 1;
# caras que não tem minimum_payments mas tem algum valor pago (!???)

# oneoff pode ficar zerado se todas as compras forem parceladas

# Verificar se há IDs duplicados
df |>
  count(cust_id) |>
  filter(n > 1)

# Inspecionar o único caso sem credit_limit
df |>
  filter(is.na(credit_limit)) |>
  glimpse()
# Talvez remover esse cara?

# Comparar clientes com e sem minimum_payments ausente
# (maioria dos NAs ocorre quando payments == 0)
df |>
  mutate(min_pay_na = is.na(minimum_payments)) |>
  summarise(
    n = n(),
    pct_payments_leq100 = mean(payments <= 100),
    median_balance = median(balance),
    median_purchases = median(purchases),
    median_payments = median(payments),
    mean_cash_advance = mean(cash_advance), # Mediana é zero
    .by = min_pay_na
  )
# Há uma diferença grande entre os NAs e os que pagaram algum valor, mesmo que baixo.
# Quase 80% dos caras sem minimum_payments tem valor pago total menor que $100
# Metade tem balance (valor da fatura/dívida) menor que $17

# Tem uns caras que não tem minimum_payments mas tem algum valor pago (!???)
df |> filter(is.na(minimum_payments), payments > 0) |> glimpse()

# Distribuição de tenure (85% têm janela completa de 12 meses)
df |>
  count(tenure) |>
  mutate(pct = label_percent(accuracy = 0.1)(n / sum(n)))

# Checar se purchases é oneoff_purchases + installments_purchases
df |>
  filter(
    !near(abs(purchases - (oneoff_purchases + installments_purchases)), 0)
  ) |>
  select(
    cust_id,
    purchases,
    oneoff_purchases,
    installments_purchases
  ) |>
  mutate(diff = purchases - (oneoff_purchases + installments_purchases))
# No geral é sim, exceto em 19 casos, e nesses 19 todos tem purchases ABAIXO da soma de oneoff e installments

# Compras zeradas mas frequência > 0
df |>
  filter(purchases == 0, purchases_frequency > 0) |>
  glimpse()
# Só um caso, talvez remover do dataset...

# Frequências impossíveis?
df |>
  filter(if_any(ends_with("frequency"), \(x) x > 1 | x < 0)) |>
  glimpse()
# Tem 8 casos de cash_advance_frequency acima de 1, todos com tenure < 12, talvez algum erro no cálculo

# Utilização do limite de crédito (balance / credit_limit)
df |>
  filter(!is.na(credit_limit), credit_limit > 0) |>
  mutate(
    faixa_utilizacao = cut(
      balance / credit_limit,
      breaks = c(-Inf, 0.2, 0.4, 0.6, 0.8, 1, Inf),
      labels = c(
        "0% a 20%",
        "20% a 40%",
        "40% a 60%",
        "60% a 80%",
        "80% a 100%",
        "> 100%"
      )
    )
  ) |>
  count(faixa_utilizacao) |>
  mutate(
    pct = n / sum(n),
    over_limit = faixa_utilizacao == "> 100%"
  ) |>
  ggplot(aes(x = faixa_utilizacao, y = n, fill = over_limit)) +
  geom_col(show.legend = FALSE) +
  geom_text(
    aes(label = str_glue("{n}\n({label_percent(accuracy = 0.1)(pct)})")),
    vjust = -0.25,
    size = 3.2
  ) +
  scale_fill_manual(values = c("FALSE" = "#2c7fb8", "TRUE" = "#e34a33")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.14))) +
  labs(
    title = "Utilização do limite de crédito pelos clientes",
    x = "Percentual do limite consumido (balance / credit_limit)",
    y = "Número de clientes"
  ) +
  theme_minimal()

# # Histogramas na escala original
# df |>
#   select(
#     credit_limit,
#     balance,
#     purchases,
#     payments,
#     cash_advance
#   ) |>
#   pivot_longer(everything(), names_to = "variavel", values_to = "valor") |>
#   ggplot(aes(x = valor)) +
#   geom_histogram(bins = 35, fill = "#2c7fb8", color = "white", na.rm = TRUE) +
#   facet_wrap(~variavel, scales = "free") +
#   labs(
#     title = "Distribuição das principais variáveis (escala original)",
#     x = NULL,
#     y = "Clientes"
#   ) +
#   theme_minimal(base_size = 10)

# # Histogramas em log1p para variáveis monetárias e de contagem
# df |>
#   select(
#     credit_limit,
#     balance,
#     purchases,
#     payments,
#     cash_advance
#   ) |>
#   pivot_longer(everything(), names_to = "variavel", values_to = "valor") |>
#   ggplot(aes(x = log1p(valor))) +
#   geom_histogram(bins = 35, fill = "#41ab5d", color = "white", na.rm = TRUE) +
#   facet_wrap(~variavel, scales = "free") +
#   labs(
#     title = "Principais variáveis após transformação log1p",
#     x = "log(1 + x)",
#     y = "Clientes"
#   ) +
#   theme_minimal(base_size = 10)

#
#
#

# Combinar em um plot
make_dist_col <- function(var_name) {
  d <- df |>
    filter(!is.na(.data[[var_name]]), .data[[var_name]] <= 30000)

  p1 <- ggplot(d, aes(x = .data[[var_name]])) +
    geom_histogram(bins = 30, boundary = 0, fill = "#2c7fb8", color = "white") +
    scale_x_continuous(labels = label_number(scale = 1e-3, suffix = "k")) +
    coord_cartesian(xlim = c(0, 30000)) +
    labs(
      title = var_name,
      x = NULL,
      y = if (var_name == "credit_limit") "Clientes" else NULL
    ) +
    theme_minimal(base_size = 9) +
    theme(
      plot.title = element_text(face = "bold", hjust = 0.5, size = 9),
      panel.grid = element_blank(),
      axis.text.y = element_blank(),
      axis.ticks.y = element_blank(),
      axis.line.x = element_line(color = "grey75", linewidth = 0.3),
      plot.margin = margin(4, 5, 2, 5)
    )

  p2 <- ggplot(d, aes(x = log1p(.data[[var_name]]))) +
    geom_histogram(bins = 30, boundary = 0, fill = "#41ab5d", color = "white") +
    coord_cartesian(xlim = c(0, log1p(30000))) +
    labs(
      x = NULL,
      y = if (var_name == "credit_limit") "Clientes" else NULL
    ) +
    theme_minimal(base_size = 9) +
    theme(
      panel.grid = element_blank(),
      axis.text.y = element_blank(),
      axis.ticks.y = element_blank(),
      axis.line.x = element_line(color = "grey75", linewidth = 0.3),
      plot.margin = margin(2, 5, 4, 5)
    )

  wrap_elements(panel = p1 / p2) +
    theme(
      plot.background = element_rect(
        color = "grey82",
        fill = "white",
        linewidth = 0.5
      ),
      plot.margin = margin(4, 6, 4, 6)
    )
}

p_legend <- tibble(
  x = c(0, 1),
  escala = fct_inorder(c("Escala original", "Transformação log(1 + x)"))
) |>
  ggplot(aes(x = x, y = 0, fill = escala)) +
  geom_tile(alpha = 0) +
  scale_fill_manual(
    name = NULL,
    values = c(
      "Escala original" = "#2c7fb8",
      "Transformação log(1 + x)" = "#41ab5d"
    )
  ) +
  guides(fill = guide_legend(override.aes = list(alpha = 1))) +
  theme_void(base_size = 9) +
  theme(
    legend.position = "top",
    legend.justification = "left",
    legend.key.size = unit(0.38, "cm"),
    legend.margin = margin(0, 0, 0, 0),
    plot.margin = margin(0, 0, 0, 0)
  )

(p_legend /
  wrap_plots(
    map(
      c("credit_limit", "balance", "purchases", "payments", "cash_advance"),
      make_dist_col
    ),
    nrow = 1
  )) +
  plot_layout(heights = c(0.06, 1)) +
  plot_annotation(
    title = "Distribuição das 5 principais variáveis",
    subtitle = "Valores truncados em 30k na escala original e em ~10.3 na escala transformada",
    theme = theme()
  )

#
#
#

# Matriz de correlação de Pearson ordenada por agrupamento hierárquico
# df |>
#   select(-cust_id) |>
#   cor(use = "pairwise.complete.obs", method = "pearson") |>
#   corrplot(
#     method = "color",
#     type = "upper",
#     order = "hclust",
#     addCoef.col = "black",
#     number.cex = 0.65,
#     tl.cex = 0.75,
#     tl.col = "black",
#     diag = FALSE,
#     title = "Correlação de Pearson (ordenada por hclust)",
#     mar = c(0, 0, 2, 0)
#   )

# Matriz de correlação de Spearman ordenada por agrupamento hierárquico
df |>
  select(-cust_id) |>
  cor(use = "pairwise.complete.obs", method = "spearman") |>
  corrplot(
    method = "color",
    type = "upper",
    order = "hclust",
    addCoef.col = "black",
    number.cex = 0.65,
    tl.cex = 0.75,
    tl.col = "black",
    diag = FALSE,
    title = "Correlação de Spearman (ordenada por hclust)",
    mar = c(0, 0, 2, 0)
  )

# # Comparação direta: pares com maior diferença entre Pearson e Spearman
# df |>
#   select(-cust_id) |>
#   cor(use = "pairwise.complete.obs", method = "pearson") |>
#   as.data.frame() |>
#   rownames_to_column("var1") |>
#   pivot_longer(-var1, names_to = "var2", values_to = "pearson") |>
#   filter(var1 < var2) |>
#   inner_join(
#     df |>
#       select(-cust_id) |>
#       cor(use = "pairwise.complete.obs", method = "spearman") |>
#       as.data.frame() |>
#       rownames_to_column("var1") |>
#       pivot_longer(-var1, names_to = "var2", values_to = "spearman") |>
#       filter(var1 < var2),
#     by = join_by(var1, var2)
#   ) |>
#   mutate(
#     diff = spearman - pearson,
#     across(c(pearson, spearman, diff), \(x) round(x, 3))
#   ) |>
#   arrange(desc(abs(diff))) |>
#   print(n = 20)

# Matriz de correlação de Pearson após log1p nas variáveis monetárias/contagem
df |>
  select(-cust_id) |>
  mutate(across(
    c(
      balance,
      purchases,
      oneoff_purchases,
      installments_purchases,
      cash_advance,
      purchases_trx,
      cash_advance_trx,
      credit_limit,
      payments,
      minimum_payments
    ),
    log1p
  )) |>
  cor(use = "pairwise.complete.obs", method = "pearson") |>
  corrplot(
    method = "color",
    type = "upper",
    order = "hclust",
    addCoef.col = "black",
    number.cex = 0.65,
    tl.cex = 0.75,
    tl.col = "black",
    diag = FALSE,
    title = "Correlação de Pearson após log1p (ordenada por hclust)",
    mar = c(0, 0, 2, 0)
  )

# # Comparação direta: Pearson (após log1p) vs. Spearman
# df |>
#   select(-cust_id) |>
#   mutate(across(
#     c(
#       balance,
#       purchases,
#       oneoff_purchases,
#       installments_purchases,
#       cash_advance,
#       purchases_trx,
#       cash_advance_trx,
#       credit_limit,
#       payments,
#       minimum_payments
#     ),
#     log1p
#   )) |>
#   cor(use = "pairwise.complete.obs", method = "pearson") |>
#   as.data.frame() |>
#   rownames_to_column("var1") |>
#   pivot_longer(-var1, names_to = "var2", values_to = "pearson_log1p") |>
#   filter(var1 < var2) |>
#   inner_join(
#     df |>
#       select(-cust_id) |>
#       cor(use = "pairwise.complete.obs", method = "spearman") |>
#       as.data.frame() |>
#       rownames_to_column("var1") |>
#       pivot_longer(-var1, names_to = "var2", values_to = "spearman") |>
#       filter(var1 < var2),
#     by = join_by(var1, var2)
#   ) |>
#   mutate(
#     diff = spearman - pearson_log1p,
#     across(c(pearson_log1p, spearman, diff), \(x) round(x, 3))
#   ) |>
#   arrange(desc(abs(diff))) |>
#   print(n = 20)

# # Pares de variáveis mais fortemente correlacionados (|r| >= 0.5)
# df |>
#   select(-cust_id) |>
#   cor(use = "pairwise.complete.obs") |>
#   as.data.frame() |>
#   rownames_to_column("var1") |>
#   pivot_longer(-var1, names_to = "var2", values_to = "r") |>
#   filter(var1 < var2, abs(r) >= 0.5) |>
#   arrange(desc(abs(r))) |>
#   mutate(r = round(r, 3)) |>
#   print(n = Inf)

#
#
#

# Combinação de uso: compras vs. saque (cash advance)
df |>
  count(
    usa_compras = purchases > 0,
    usa_cash_advance = cash_advance > 0
  ) |>
  mutate(pct = label_percent(accuracy = 0.1)(n / sum(n)))

# Compras vs. Cash Advance (escala log1p), colorido por pagamento integral
df |>
  ggplot(aes(
    x = log1p(purchases),
    y = log1p(cash_advance),
    color = prc_full_payment
  )) +
  geom_point(alpha = 0.35, size = 1.2) +
  scale_color_viridis_c(option = "plasma", labels = label_percent()) +
  labs(
    title = "Perfis de uso: Compras vs. Cash Advance",
    x = "log1p(Purchases)",
    y = "log1p(Cash Advance)",
    color = "% Pagamento\nIntegral"
  ) +
  theme_minimal()

# Utilização de limite (balance / credit_limit) vs. pagamento integral
df |>
  filter(!is.na(credit_limit), credit_limit > 0) |>
  mutate(utilizacao = pmin(balance / credit_limit, 1.5)) |>
  ggplot(aes(x = utilizacao, y = prc_full_payment)) +
  geom_point(alpha = 0.2, size = 1, color = "#2c7fb8") +
  geom_smooth(method = "loess", color = "#e34a33", se = FALSE) +
  scale_x_continuous(labels = label_percent()) +
  scale_y_continuous(labels = label_percent()) +
  labs(
    title = "Utilização do limite vs. Proporção de pagamento integral",
    subtitle = "Utilização truncada em 150% para visualização",
    x = "Balance / Credit Limit",
    y = "PRC Full Payment"
  ) +
  theme_minimal()
