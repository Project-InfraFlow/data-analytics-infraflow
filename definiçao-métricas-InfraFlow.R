library(readxl)
library(dplyr)
library(ggplot2)

#Exportando arquivo com registros das capturas
df_captura <- read_excel("C:\\SPTech\\2ºSemestre\\PESQUISA E INOVAÇÃO\\captura_dados_componentes.xlsx", skip = 1)

print(df_captura)

#Removendo colunas não necessárias para a análise como "usuário" e "timestamp"
new_captura <- df_captura[, -c(2, 7)]

print(new_captura)

#Transformando os dados em valores númericos 
new_captura[] <- lapply(new_captura, as.numeric)

#Criando a coluna de Memória Livre (%), essencial para alertas.
new_captura <- new_captura %>%
  mutate(porce_memoria_livre = 100 - porce_memoria_RAM)

#Criando as colunas de MB para melhorar a leitura dos coeficientes na regressão.
new_captura <- new_captura %>%
  mutate(
    mb_sent = bytes_sent / 1000000,
    mb_recv = bytes_recv / 1000000
  )

#---------Análises iniciais----------

#RETRATO GERAL: mínimo, 1º quartil, mediana, média, 3º quartil e máximo de cada coluna.
summary(new_captura)

#MÉDIAS E DESVIOS PADRÃO 

new_captura$bytes_sent <- as.numeric(gsub(",", ".", new_captura$bytes_sent))
new_captura$bytes_recv <- as.numeric(gsub(",", ".", new_captura$bytes_recv))

new_captura %>%
  summarise(
    media_cpu = mean(porce_cpu, na.rm = TRUE),
    sd_cpu = sd(porce_cpu, na.rm = TRUE),
    
    media_ram = mean(porce_memoria_RAM, na.rm = TRUE),
    sd_ram = sd(porce_memoria_RAM, na.rm = TRUE),
    
    media_disco = mean(porce_disco, na.rm = TRUE),
    sd_disco = sd(porce_disco, na.rm = TRUE),
    
    media_memlivre = mean(100 - porce_memoria_RAM, na.rm = TRUE),
    sd_memlivre = sd(100 - porce_memoria_RAM, na.rm = TRUE),
    
    media_sent = mean(bytes_sent, na.rm = TRUE),
    sd_sent = sd(bytes_sent, na.rm = TRUE),
    
    media_recv = mean(bytes_recv, na.rm = TRUE),
    sd_recv = sd(bytes_recv, na.rm = TRUE)
  )

# ---- Correlações ----

cat("\n--- Correlações de Pearson ---\n")
cor_cpu_ram <- cor(new_captura$porce_cpu, new_captura$porce_memoria_RAM, use = "complete.obs")
cor_cpu_disk <- cor(new_captura$porce_disco, new_captura$porce_memoria_RAM, use = "complete.obs")
cor_cpu_sent <- cor(new_captura$porce_cpu, new_captura$mb_sent, use = "complete.obs")
cor_sent_recv <- cor(new_captura$mb_sent, new_captura$mb_recv, use = "complete.obs")

cat("CPU x RAM:", round(cor_cpu_ram, 3), "\n")
cat("CPU x Rede (MB enviados):", round(cor_cpu_sent, 3), "\n")
cat("Rede (enviados x recebidos):", round(cor_sent_recv, 3), "\n")
cat("CPU x Disco:", round(cor_cpu_disk, 3), "\n")

# ---- Modelos lineares simples ----
modelo_cpu_ram <- lm(porce_cpu ~ porce_memoria_RAM, data = new_captura)
modelo_cpu_disk <- lm(porce_cpu ~ porce_disco, data = new_captura)
modelo_cpu_rede <- lm(porce_cpu ~ mb_sent, data = new_captura)

cat("\n--- R² dos modelos ---\n")
cat("CPU ~ RAM:", round(summary(modelo_cpu_ram)$r.squared, 3), "\n")
cat("CPU ~ Rede:", round(summary(modelo_cpu_rede)$r.squared, 3), "\n")
cat("CPU ~ Disco:", round(summary(modelo_cpu_disk)$r.squared, 3), "\n")

# ---- Gráficos ----

# 1. Dispersão CPU x RAM
ggplot(new_captura, aes(x = porce_memoria_RAM, y = porce_cpu)) +
  geom_point(color = "#1f77b4", alpha = 0.6) +
  geom_smooth(method = "lm", se = FALSE, color = "red") +
  labs(title = "Correlação entre CPU e Uso de RAM",
       x = "Uso de Memória RAM (%)", y = "Uso de CPU (%)") +
  theme_minimal()

# 2. Dispersão CPU x Rede (MB enviados)
ggplot(new_captura, aes(x = mb_sent, y = porce_cpu)) +
  geom_point(color = "#2ca02c", alpha = 0.6) +
  geom_smooth(method = "lm", se = FALSE, color = "red") +
  labs(title = "Correlação entre CPU e Tráfego de Rede (Enviados)",
       x = "Tráfego de Rede (MB enviados)", y = "Uso de CPU (%)") +
  theme_minimal()


# 3. Dispersão CPU x Disco 
ggplot(new_captura, aes(x = porce_disco, y = porce_cpu)) +
  geom_point(color = "#006060", alpha = 0.6) +
  geom_smooth(method = "lm", se = FALSE, color = "red") +
  labs(title = "Correlação entre CPU e Disco",
       x = "Uso do disco (%)", y = "Uso de CPU (%)") +
  theme_minimal()

# 4. Boxplot das principais métricas
new_captura %>%
  select(porce_cpu, porce_memoria_RAM, porce_disco) %>%
  tidyr::pivot_longer(cols = everything(), names_to = "Métrica", values_to = "Valor") %>%
  ggplot(aes(x = Métrica, y = Valor, fill = Métrica)) +
  geom_boxplot(alpha = 0.7) +
  labs(title = "Distribuição das Principais Métricas do Sistema", x = "", y = "Percentual (%)") +
  theme_minimal() +
  theme(legend.position = "none")

# 5. Gráfico temporal (exige coluna de tempo)
ggplot(new_captura, aes(x = 1:nrow(new_captura))) +
  geom_line(aes(y = porce_cpu, color = "CPU")) +
  geom_line(aes(y = porce_memoria_RAM, color = "RAM")) +
  geom_line(aes(y = porce_disco, color = "Disco")) +
  labs(title = "Evolução temporal das métricas de hardware",
       x = "Registro (tempo)", y = "Uso (%)") +
  scale_color_manual(values = c("CPU"="#1f77b4", "RAM"="#ff7f0e", "Disco"="#2ca02c")) +
  theme_minimal()
