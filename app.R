
##DASHBOARD TECENDO FUTUROS - PILOTO

# No topo do arquivo app.R, substitua as linhas de pasta/arquivo por apenas:
df_raw <- read_csv("tecendo-futuros-respostas-2026-12-21.csv", show_col_types = FALSE)

pacotes <- c("shiny", "bslib", "tidyverse", "plotly", "DT", "scales")
novos <- pacotes[!(pacotes %in% installed.packages()[,"Package"])]
if(length(novos)) install.packages(novos)

library(shiny)
library(bslib)
library(tidyverse)
library(plotly)
library(DT)
library(scales)

# 2. Carregar e preparar o banco de dados
arquivo <- file.path(pasta, "tecendo-futuros-respostas-2026-12-21.csv")
df_raw <- read_csv(arquivo, show_col_types = FALSE)

limpar_num <- function(x) as.numeric(ifelse(x %in% c("NS", "NR", "NA", ""), NA, x))

df <- df_raw %>%
  mutate(
    receita_num  = limpar_num(receita_mes),
    gasto_num    = limpar_num(gasto_mes),
    sobra_num    = limpar_num(sobra_mes),
    horas_semana = dias_semana * horas_dia,
    bairro_limpo = str_trim(bairro),
    mei_label = recode(mei,
                       "em_dia" = "Tenho, em dia",
                       "parado" = "Tenho, parado/atrasado",
                       "nao"    = "Não tenho"
    )
  )

# 3. Catálogo Oficial das Questões (Organizado pelos 11 Blocos do Questionário v.06)
catalogo_questoes <- tribble(
  ~bloco, ~id, ~titulo, ~tipo, ~alvo, ~col_texto,
  
  # --- IDENTIFICAÇÃO E BLOCO 01 ---
  "Identificação e Bloco 01 — Consentimento", "id_aplicador", "ID · Aplicador(a) da entrevista", "barras_simples", "aplicador", NA,
  "Identificação e Bloco 01 — Consentimento", "id_local", "ID · Local de aplicação", "barras_simples", "local", "local__outro_texto",
  "Identificação e Bloco 01 — Consentimento", "id_duracao", "ID · Duração total da entrevista (minutos)", "numerica", "duracao_total_min", NA,
  "Identificação e Bloco 01 — Consentimento", "q1_2", "1.2 A senhora mora em Mossoró?", "barras_simples", "mora_mossoro", NA,
  "Identificação e Bloco 01 — Consentimento", "q1_2a_zona", "1.2a Local de moradia (Zona urbana ou rural)", "barras_simples", "zona", NA,
  "Identificação e Bloco 01 — Consentimento", "q1_2a_bairro", "1.2a Bairro de residência em Mossoró", "tabela_aberta", "bairro_limpo", NA,
  
  # --- BLOCO 02 — PERFIL ---
  "Bloco 02 — Perfil", "q2_1", "2.1 Quantos anos a senhora tem? (Idade)", "numerica", "idade", NA,
  "Bloco 02 — Perfil", "q2_2", "2.2 Cor ou raça autodeclarada", "barras_simples", "cor_raca", NA,
  "Bloco 02 — Perfil", "q2_3", "2.3 Até que ano a senhora estudou? (Escolaridade)", "barras_simples", "escolaridade", NA,
  "Bloco 02 — Perfil", "q2_4", "2.4 Leitura e escrita (aplicada se não concluiu ensino médio)", "barras_simples", "leitura", NA,
  "Bloco 02 — Perfil", "q2_5", "2.5 A senhora nasceu no Brasil?", "barras_simples", "nasceu_brasil", NA,
  "Bloco 02 — Perfil", "q2_6", "2.6 Dificuldades funcionais no dia a dia (Matriz a–f)", "likert_bloco", "funcionalidade__", NA,
  "Bloco 02 — Perfil", "q2_7", "2.7 Contando com a senhora, quantas pessoas moram na casa?", "numerica", "pessoas_casa", NA,
  "Bloco 02 — Perfil", "q2_8", "2.8 Programas/benefícios que a família recebe [Múltipla]", "barras_multipla", "beneficios__", "beneficios__outro_texto",
  "Bloco 02 — Perfil", "q2_9", "2.9 O dinheiro que sustenta a casa vem principalmente de quem?", "barras_simples", "sustento", NA,
  
  # --- BLOCO 03 — ATIVIDADE PRODUTIVA ---
  "Bloco 03 — Atividade Produtiva", "q3_1", "3.1 Que tipo de artesanato a senhora faz? [Múltipla]", "barras_multipla", "tipo_artesanato__", "tipo_artesanato__outro_texto",
  "Bloco 03 — Atividade Produtiva", "q3_2", "3.2 Qual é o carro-chefe (o que mais faz e mais vende)?", "tabela_aberta", "carro_chefe", NA,
  "Bloco 03 — Atividade Produtiva", "q3_3", "3.3 Há quantos anos a senhora trabalha com isso?", "barras_simples", "anos_atividade", NA,
  "Bloco 03 — Atividade Produtiva", "q3_4", "3.4 Com quem a senhora aprendeu o que faz?", "barras_simples", "aprendeu_com", "aprendeu_com__outro_texto",
  "Bloco 03 — Atividade Produtiva", "q3_5", "3.5 Onde a senhora trabalha?", "barras_simples", "local_trabalho", "local_trabalho__outro_texto",
  "Bloco 03 — Atividade Produtiva", "q3_6", "3.6 Quem ajuda a senhora a produzir? [Até 3]", "barras_multipla", "ajuda_producao__", NA,
  "Bloco 03 — Atividade Produtiva", "q3_7", "3.7 Quantas pessoas ajudam, sem contar a senhora?", "numerica", "pessoas_ajudam", NA,
  "Bloco 03 — Atividade Produtiva", "q3_8", "3.8 O que mais impediria de atender encomenda grande? [Até 3]", "barras_multipla", "impede_producao__", "impede_producao__outro_texto",
  "Bloco 03 — Atividade Produtiva", "q3_8_prim", "3.8 (1º citado) Principal entrave citado primeiro", "barras_simples", "impede_producao_primeiro", NA,
  
  # --- BLOCO 04 — FORMALIZAÇÃO ---
  "Bloco 04 — Formalização", "q4_1", "4.1 A senhora tem o cadastro de MEI?", "barras_simples", "mei", NA,
  "Bloco 04 — Formalização", "q4_1a", "4.1a (Se não tem/parado) Tem interesse em se formalizar?", "barras_simples", "interesse_formalizar", NA,
  "Bloco 04 — Formalização", "q4_2", "4.2 A senhora tem a Carteira do Artesão?", "barras_simples", "carteira_artesao", NA,
  "Bloco 04 — Formalização", "q4_3", "4.3 Quando vende, a senhora dá nota fiscal?", "barras_simples", "nota_fiscal", NA,
  "Bloco 04 — Formalização", "q4_4", "4.4 A senhora paga INSS (como autônoma, MEI ou outro)?", "barras_simples", "inss", NA,
  "Bloco 04 — Formalização", "q4_5", "4.5 Já pegou ou tentou pegar empréstimo para o artesanato?", "barras_simples", "emprestimo", NA,
  
  # --- BLOCO 05 — COMERCIALIZAÇÃO ---
  "Bloco 05 — Comercialização", "q5_1", "5.1 Lugares e jeitos de vender que usa hoje (Itens a–l)", "barras_multipla", "canais__", "outros_canais",
  "Bloco 05 — Comercialização", "q5_2", "5.2 Desses canais, qual rende mais venda?", "barras_simples", "canal_principal", NA,
  "Bloco 05 — Comercialização", "q5_3", "5.3 Comparando com o que produz no mês, consegue vender tudo?", "barras_simples", "vende_tudo", NA,
  "Bloco 05 — Comercialização", "q5_4", "5.4 O que mais atrapalha a senhora a vender? [Até 3]", "barras_multipla", "atrapalha_vender__", "atrapalha_vender__outro_texto",
  "Bloco 05 — Comercialização", "q5_5", "5.5 Como as pessoas ficam sabendo do seu trabalho? [Múltipla]", "barras_multipla", "divulgacao__", NA,
  "Bloco 05 — Comercialização", "q5_6", "5.6 Se pudesse escolher, onde gostaria de vender mais?", "barras_simples", "gostaria_vender", "gostaria_vender__outro_texto",
  "Bloco 05 — Comercialização", "q5_7", "5.7 Como a senhora recebe pelas vendas? [Múltipla]", "barras_multipla", "pagamentos__", NA,
  
  # --- BLOCO 06 — SITUAÇÃO FINANCEIRA ---
  "Bloco 06 — Situação Financeira", "q6_1", "6.1 Quanto entrou com vendas no mês anterior? (R$)", "numerica", "receita_num", NA,
  "Bloco 06 — Situação Financeira", "q6_2", "6.2 Quanto gastou comprando material e insumos? (R$)", "numerica", "gasto_num", NA,
  "Bloco 06 — Situação Financeira", "q6_3", "6.3 Quanto sobrou (lucro líquido) no mês anterior? (R$)", "numerica", "sobra_num", NA,
  "Bloco 06 — Situação Financeira", "q6_4", "6.4 O mês anterior foi um mês normal, fraco ou bom de venda?", "barras_simples", "tipo_mes", NA,
  "Bloco 06 — Situação Financeira", "q6_5", "6.5 Num mês normal, quanto sobra com artesanato? (Faixa)", "barras_simples", "faixa_sobra", NA,
  "Bloco 06 — Situação Financeira", "q6_6", "6.6 Renda familiar mensal total (todos da casa)", "barras_simples", "renda_familiar", NA,
  "Bloco 06 — Situação Financeira", "q6_7", "6.7 Separa o dinheiro do artesanato do dinheiro da casa?", "barras_simples", "separa_dinheiro", NA,
  "Bloco 06 — Situação Financeira", "q6_8", "6.8 Anota o que entra e o que sai?", "barras_simples", "anota", NA,
  "Bloco 06 — Situação Financeira", "q6_9", "6.9 Sabe quanto custa, em material, fazer uma peça sua?", "barras_simples", "sabe_custo", NA,
  "Bloco 06 — Situação Financeira", "q6_10", "6.10 Calcula o preço somando material + tempo de trabalho?", "barras_simples", "preco_tempo", NA,
  "Bloco 06 — Situação Financeira", "q6_11", "6.11 Situações já vividas com o preço [Múltipla]", "barras_multipla", "situacoes_preco__", NA,
  "Bloco 06 — Situação Financeira", "q6_12", "6.12 Tem conta em banco no seu nome?", "barras_simples", "conta_banco", NA,
  
  # --- BLOCO 07 — USO DE TECNOLOGIA ---
  "Bloco 07 — Uso de Tecnologia", "q7_1_cel", "7.1 Tipo de celular que possui", "barras_simples", "celular", NA,
  "Bloco 07 — Uso de Tecnologia", "q7_1_net", "7.1 Como acessa a internet [Múltipla]", "barras_multipla", "internet__", NA,
  "Bloco 07 — Uso de Tecnologia", "q7_2", "7.2 O que a senhora usa no celular? [Múltipla]", "barras_multipla", "apps__", NA,
  "Bloco 07 — Uso de Tecnologia", "q7_3", "7.3 Frequência de venda/divulgação por WhatsApp ou Redes", "barras_simples", "freq_redes", NA,
  "Bloco 07 — Uso de Tecnologia", "q7_4", "7.4 Maior dificuldade no celular e na internet", "barras_simples", "dificuldade_tec", NA,
  
  # --- BLOCO 08 — ROTINA E CUIDADO ---
  "Bloco 08 — Rotina e Cuidado", "q8_1_dias", "8.1 Dias por semana dedicados ao artesanato", "numerica", "dias_semana", NA,
  "Bloco 08 — Rotina e Cuidado", "q8_1_horas", "8.1 Horas por dia dedicadas ao artesanato", "numerica", "horas_dia", NA,
  "Bloco 08 — Rotina e Cuidado", "q8_1_total", "8.1 Carga horária semanal total (Dias × Horas)", "numerica", "horas_semana", NA,
  "Bloco 08 — Rotina e Cuidado", "q8_2", "8.2 Quem depende dos cuidados da senhora? [Múltipla]", "barras_multipla", "cuidados__", NA,
  "Bloco 08 — Rotina e Cuidado", "q8_3", "8.3 Quem faz a maior parte do serviço doméstico na casa?", "barras_simples", "trabalho_domestico", NA,
  
  # --- BLOCO 09 — ORGANIZAÇÃO COLETIVA ---
  "Bloco 09 — Organização Coletiva", "q9_1", "9.1 Participa de associação, cooperativa ou grupo? [Múltipla]", "barras_multipla", "participa__", NA,
  "Bloco 09 — Organização Coletiva", "q9_1a", "9.1a Qual associação ou grupo participa? (Texto)", "tabela_aberta", "qual_associacao", NA,
  "Bloco 09 — Organização Coletiva", "q9_2", "9.2 Há quanto tempo participa do grupo/associação?", "barras_simples", "participa_tempo", NA,
  "Bloco 09 — Organização Coletiva", "q9_3", "9.3 Frequência de participação nas reuniões e atividades", "barras_simples", "participa_freq", NA,
  "Bloco 09 — Organização Coletiva", "q9_4", "9.4 Experiências de ação coletiva com outras mulheres [Múltipla]", "barras_multipla", "fez_junto__", NA,
  
  # --- BLOCO 10 — AUTONOMIA ECONÔMICA ---
  "Bloco 10 — Autonomia Econômica", "q10_matriz", "10.1 a 10.7 Escala de Autonomia Econômica (Visão Geral)", "likert_bloco", "autonomia__", NA,
  "Bloco 10 — Autonomia Econômica", "q10_1", "10.1 O dinheiro que eu ganho, sou eu quem decide como gastar", "barras_simples", "autonomia__10_1", NA,
  "Bloco 10 — Autonomia Econômica", "q10_2", "10.2 Eu consigo guardar um dinheiro meu, nem que seja pouco", "barras_simples", "autonomia__10_2", NA,
  "Bloco 10 — Autonomia Econômica", "q10_3", "10.3 Quando preciso comprar material, compro sem pedir a ninguém", "barras_simples", "autonomia__10_3", NA,
  "Bloco 10 — Autonomia Econômica", "q10_4", "10.4 Eu posso sair para vender ou para um curso quando decido", "barras_simples", "autonomia__10_4", NA,
  "Bloco 10 — Autonomia Econômica", "q10_5", "10.5 Em casa, o que eu penso sobre dinheiro é levado em conta", "barras_simples", "autonomia__10_5", NA,
  "Bloco 10 — Autonomia Econômica", "q10_6", "10.6 O que ganho com o artesanato faz diferença no sustento", "barras_simples", "autonomia__10_6", NA,
  "Bloco 10 — Autonomia Econômica", "q10_7", "10.7 Eu me considero dona do meu próprio negócio", "barras_simples", "autonomia__10_7", NA,
  
  # --- BLOCO 11 — NECESSIDADES FORMATIVAS ---
  "Bloco 11 — Necessidades Formativas", "q11_1_esp", "11.1 O que sente que mais precisa aprender [Espontâneo]", "tabela_aberta", "aprender_espontaneo", NA,
  "Bloco 11 — Necessidades Formativas", "q11_1_et1", "11.1 (Etapa 1) Assuntos que mais interessam [Até 2]", "barras_multipla", "formacao_assuntos__", NA,
  "Bloco 11 — Necessidades Formativas", "q11_1a_et2", "11.1a (Etapa 2) Tópicos específicos escolhidos [Até 3]", "barras_multipla", "formacao__", NA,
  "Bloco 11 — Necessidades Formativas", "q11_2", "11.2 Interesse em participar dos cursos e acompanhamento", "barras_simples", "interesse_projeto", NA,
  "Bloco 11 — Necessidades Formativas", "q11_3", "11.3 Interesse em ter as peças no catálogo no WhatsApp", "barras_simples", "interesse_catalogo", NA,
  "Bloco 11 — Necessidades Formativas", "q11_4", "11.4 Observações registradas na entrevista", "tabela_aberta", "observacoes", NA
)

# 4. Dicionário de tradução de códigos para os rótulos exatos do questionário
traduzir_rotulos <- function(vetor) {
  mapa <- c(
    "sim" = "Sim", "nao" = "Não", "talvez" = "Talvez", "NS" = "Não sabe (NS)", "NR" = "Não respondeu (NR)",
    "feira" = "Feira", "urbana" = "Zona urbana", "rural" = "Zona rural",
    "parda" = "Parda", "branca" = "Branca", "preta" = "Preta",
    "fund_incompleto" = "Começou fundamental e não terminou",
    "medio_incompleto" = "Começou ensino médio e não terminou",
    "medio_completo" = "Terminou o ensino médio",
    "superior_incompleto" = "Fez faculdade, mas não terminou",
    "superior_completo" = "Completou a faculdade",
    "pos" = "Tenho pós-graduação",
    "sem_dificuldade" = "Sem dificuldade", "com_dificuldade" = "Com dificuldade",
    "eu" = "De mim", "eu_e_outra" = "De mim e de outra pessoa, juntos", "outra" = "De outra pessoa",
    "beneficios__bolsa_familia" = "Bolsa Família", "beneficios__bpc" = "BPC",
    "beneficios__aposentadoria" = "Aposentadoria / pensão", "beneficios__cadunico" = "CadÚnico",
    "beneficios__outro" = "Outro benefício", "beneficios__nenhum" = "Nenhum",
    "funcionalidade__a_enxergar" = "a) Enxergar, mesmo usando óculos",
    "funcionalidade__b_ouvir" = "b) Ouvir, mesmo usando aparelho",
    "funcionalidade__c_caminhar" = "c) Caminhar ou subir degraus",
    "funcionalidade__d_lembrar" = "d) Lembrar das coisas ou se concentrar",
    "funcionalidade__e_cuidar" = "e) Cuidar de si sozinha (banho, vestir)",
    "funcionalidade__f_comunicar" = "f) Comunicar-se / fazer-se entender",
    "tipo_artesanato__renda_bordado" = "Renda / bordado", "tipo_artesanato__costura" = "Costura",
    "tipo_artesanato__croche_trico" = "Crochê / tricô", "tipo_artesanato__barro" = "Barro / cerâmica",
    "tipo_artesanato__madeira" = "Madeira", "tipo_artesanato__palha" = "Palha / fibra",
    "tipo_artesanato__couro" = "Couro", "tipo_artesanato__biojoia" = "Biojoia / semente",
    "tipo_artesanato__reciclado" = "Material reciclado", "tipo_artesanato__comida" = "Comida artesanal",
    "tipo_artesanato__outro" = "Outro",
    "menos_2" = "Menos de 2 anos", "2_4" = "De 2 a 4 anos", "5_9" = "De 5 a 9 anos",
    "10_19" = "De 10 a 19 anos", "20_mais" = "20 anos ou mais",
    "familia" = "Mãe, avó, família", "comunidade" = "Vizinhas, gente da comunidade",
    "curso" = "Curso / oficina", "sozinha" = "Sozinha (vídeo, revista)", "outro" = "Outro",
    "canto_proprio" = "Canto só para o artesanato", "casa_tarefas" = "Em casa, no meio das tarefas",
    "ajuda_producao__ninguem" = "Ninguém, produzo sozinha", "ajuda_producao__familiares" = "Familiares",
    "ajuda_producao__colegas" = "Colegas do grupo/associação", "ajuda_producao__pagas" = "Ajudantes pagas",
    "impede_producao__tempo_casa" = "Falta de tempo (casa e família)",
    "impede_producao__falta_ajuda" = "Falta quem me ajude a produzir",
    "impede_producao__saude" = "Saúde",
    "impede_producao__sem_dinheiro" = "Falta dinheiro para material/investir",
    "impede_producao__material_caro" = "Material caro",
    "impede_producao__material_dificil" = "Material difícil de achar ou longe",
    "impede_producao__material_ruim" = "Material de qualidade ruim",
    "impede_producao__equipamento" = "Falta equipamento / velho / emprestado",
    "impede_producao__espaco" = "Falta espaço para produzir",
    "impede_producao__outro" = "Outro", "impede_producao__nada" = "Nada impede",
    "tempo_casa" = "Falta de tempo (casa/família)", "falta_ajuda" = "Falta quem ajude",
    "equipamento" = "Falta equipamento", "sem_dinheiro" = "Falta dinheiro para material", "saude" = "Saúde",
    "em_dia" = "Tenho, em dia", "parado" = "Tenho, parado ou atrasado", "nao" = "Não tenho",
    "duvidas" = "Tenho dúvidas, preciso entender",
    "valida" = "Tenho, válida", "vencida" = "Tenho, mas venceu", "ouvi_falar" = "Não tenho, mas já ouvi falar",
    "as_vezes" = "Às vezes", "nunca_sei" = "Nunca, mas sei tirar", "nunca_nao_sei" = "Nunca, não sei como",
    "paga" = "Pago hoje", "ja_pagou" = "Já paguei antes", "aposentada" = "Sou aposentada", "nunca" = "Nunca paguei",
    "pegou" = "Peguei", "medo" = "Nunca tentei, tenho medo de dívida", "nunca_precisou" = "Nunca precisei",
    "canais__a_casa" = "a) Em casa, para vizinhos/conhecidos", "canais__b_encomenda" = "b) Por encomenda",
    "canais__c_feira_cidade" = "c) Feira ou evento aqui na cidade", "canais__d_feira_fora" = "d) Feira ou evento em outra cidade",
    "canais__e_loja_propria" = "e) Loja própria ou do grupo", "canais__f_consignacao" = "f) Loja de outra pessoa (consignação)",
    "canais__g_atravessador" = "g) Atravessador ou revendedor", "canais__h_whatsapp" = "h) WhatsApp",
    "canais__i_instagram_facebook" = "i) Instagram ou Facebook", "canais__j_site" = "j) Site de venda (Shopee, Elo7, etc.)",
    "canais__k_catalogo_projeto" = "k) Catálogo digital / chatbot do projeto", "canais__l_orgao_publico" = "l) Prefeitura, escola ou órgão público",
    "a_casa" = "a) Em casa", "b_encomenda" = "b) Por encomenda", "c_feira_cidade" = "c) Feira aqui na cidade",
    "d_feira_fora" = "d) Feira em outra cidade", "h_whatsapp" = "h) WhatsApp", "i_instagram_facebook" = "i) Instagram ou Facebook",
    "quase_tudo" = "Vendo quase tudo", "metade" = "Vendo mais ou menos a metade", "sobra" = "Sobra bastante peça parada em casa",
    "atrapalha_vender__pouco_comprador" = "Pouco comprador aqui", "atrapalha_vender__pagam_pouco" = "Pagam muito pouco",
    "atrapalha_vender__concorrencia" = "Concorrência com produto de fábrica", "atrapalha_vender__divulgacao" = "Falta divulgação",
    "atrapalha_vender__embalagem" = "Falta embalagem boa", "atrapalha_vender__ponto_venda" = "Falta ponto de venda",
    "atrapalha_vender__frete" = "Transporte / frete caro", "atrapalha_vender__tempo" = "Falta tempo para vender",
    "atrapalha_vender__produz_pouco" = "Produzo pouco", "atrapalha_vender__custo_feira" = "Custo para participar de feira",
    "atrapalha_vender__nao_sei_feira" = "Não sei como entrar em feira", "atrapalha_vender__vergonha" = "Vergonha / insegurança",
    "atrapalha_vender__tarefas" = "Tarefas da casa", "atrapalha_vender__saude" = "Saúde", "atrapalha_vender__outro" = "Outro",
    "divulgacao__boca_a_boca" = "Boca a boca (família, amigos, vizinhos)", "divulgacao__feiras" = "Nas feiras",
    "divulgacao__redes" = "Redes sociais", "divulgacao__cartao_radio" = "Cartão, panfleto ou rádio",
    "divulgacao__associacao" = "Pela associação/grupo", "divulgacao__nao_divulga" = "Não faço divulgação",
    "feiras_maiores" = "Feiras maiores", "loja" = "Loja", "internet" = "Internet / redes sociais", "site" = "Site de venda",
    "pagamentos__dinheiro" = "Dinheiro", "pagamentos__pix" = "Pix", "pagamentos__debito" = "Cartão de débito",
    "pagamentos__credito" = "Cartão de crédito", "pagamentos__fiado_parcelado" = "Fiado / parcelado",
    "normal" = "Normal", "fraco" = "Fraco", "bom" = "Bom",
    "101_300" = "R$ 101 a 300", "301_600" = "R$ 301 a 600", "601_1000" = "R$ 601 a 1.000",
    "1001_1500" = "R$ 1.001 a 1.500", "mais_1500" = "Mais de R$ 1.500",
    "751_1500" = "R$ 751 a 1.500", "1501_3000" = "R$ 1.501 a 3.000",
    "3001_4500" = "R$ 3.001 a 4.500", "mais_4500" = "Mais de R$ 4.500",
    "situacoes_preco__barato_demais" = "Vendi barato demais e ganhei menos que devia",
    "situacoes_preco__caro_nao_vendeu" = "Botei preço mais alto e não consegui vender",
    "situacoes_preco__parada_custo" = "Peça parada: vendi a preço de custo ou dei",
    "situacoes_preco__nenhuma" = "Nenhuma dessas",
    "usa_bastante" = "Tenho e uso bastante", "usa_pouco" = "Tenho, mas uso pouco",
    "smartphone" = "Smartphone meu",
    "internet__wifi_casa" = "Wi-fi em casa", "internet__dados" = "Pacote de dados do chip",
    "internet__dos_outros" = "Dos outros ou lugar público", "internet__nao" = "Não tenho",
    "apps__whatsapp" = "WhatsApp", "apps__instagram" = "Instagram", "apps__facebook" = "Facebook",
    "apps__tiktok_kwai" = "TikTok / Kwai", "apps__youtube" = "YouTube",
    "apps__banco_pix" = "Aplicativo de banco / Pix", "apps__nada" = "Nada disso",
    "quase_todo_dia" = "Quase todo dia", "semanal" = "Toda semana", "mensal" = "Uma ou duas vezes no mês",
    "nenhuma" = "Não tenho dificuldade", "nao_sabe" = "Não sei mexer direito",
    "tempo" = "Falta tempo", "golpe" = "Medo de golpe", "vergonha" = "Vergonha de aparecer",
    "cuidados__crianca_0_5" = "Criança de 0 a 5 anos", "cuidados__crianca_6_17" = "Criança/adolescente de 6 a 17 anos",
    "cuidados__idoso" = "Idoso", "cuidados__doente_deficiencia" = "Pessoa doente ou com deficiência",
    "cuidados__outro" = "Outro", "cuidados__ninguem" = "Ninguém",
    "so_eu" = "Só eu", "pouca_ajuda" = "Eu, com pouca ajuda", "outra" = "Outra pessoa faz mais",
    "participa__associacao" = "Associação", "participa__cooperativa" = "Cooperativa",
    "participa__grupo" = "Grupo produtivo ou coletivo", "participa__nenhuma" = "Não participo de nenhuma",
    "menos_1" = "Menos de 1 ano", "1_3" = "De 1 a 3 anos", "3_5" = "De 3 a 5 anos",
    "sempre" = "Sempre", "quase_nunca" = "Quase nunca",
    "fez_junto__comprou" = "Comprei material junto", "fez_junto__vendeu" = "Vendi junto (feira, loja, encomenda)",
    "fez_junto__produziu" = "Produzi junto", "fez_junto__nunca_interesse" = "Nunca, mas teria interesse",
    "fez_junto__nunca_sem_interesse" = "Nunca, e não tenho interesse",
    "concordo" = "Concordo", "mais_menos" = "Mais ou menos", "discordo" = "Discordo",
    "autonomia__10_1" = "10.1 Sou eu quem decide como gastar o dinheiro",
    "autonomia__10_2" = "10.2 Consigo guardar um dinheiro meu",
    "autonomia__10_3" = "10.3 Compro material sem pedir a ninguém",
    "autonomia__10_4" = "10.4 Posso sair para vender/curso quando decido",
    "autonomia__10_5" = "10.5 O que penso sobre dinheiro é levado em conta",
    "autonomia__10_6" = "10.6 O que ganho faz diferença no sustento da casa",
    "autonomia__10_7" = "10.7 Me considero dona do meu próprio negócio",
    "formacao_assuntos__a" = "A · Fazer o produto", "formacao_assuntos__b" = "B · Mostrar e vender",
    "formacao_assuntos__c" = "C · Celular e internet", "formacao_assuntos__d" = "D · Dinheiro e papéis",
    "formacao_assuntos__e" = "E · Trabalhar junto e se fortalecer",
    "formacao__a_tecnica_acabamento" = "A1 · Aperfeiçoar técnica e acabamento",
    "formacao__a_modelos" = "A2 · Criar modelos, cores e peças novas",
    "formacao__a_escala" = "A3 · Dar conta de encomenda grande (escala)",
    "formacao__b_banca" = "B1 · Arrumar banca e expor peças na feira",
    "formacao__b_embalagem" = "B2 · Embalagem, etiqueta e marca",
    "formacao__b_atendimento_historia" = "B3 · Atendimento e contar história da peça",
    "formacao__c_basico" = "C1 · Mexer no celular/internet com segurança",
    "formacao__c_foto_perfil" = "C2 · Tirar foto boa e cuidar do perfil",
    "formacao__c_whatsapp" = "C3 · Vender pelo WhatsApp (catálogo/status)",
    "formacao__c_frete" = "C4 · Combinar entrega e frete",
    "formacao__d_compra" = "D1 · Onde/como comprar material (inclusive junto)",
    "formacao__d_planejar_credito" = "D2 · Planejar o negócio e conseguir crédito",
    "formacao__d_marca" = "D3 · Registrar marca e proteger jeito de fazer",
    "formacao__e_grupo" = "E1 · Trabalhar em grupo, associação/cooperativa",
    "formacao__e_edital" = "E2 · Participar de edital e vender para órgão público",
    "formacao__e_confianca" = "E3 · Confiança, comunicação e organização do tempo",
    "formacao__e_direitos" = "E4 · Direitos da mulher"
  )
  ifelse(vetor %in% names(mapa), mapa[vetor], vetor)
}

# 5. Interface do Usuário (UI)
ui <- page_sidebar(
  title = "Tecendo Futuros — Painel Analítico por Bloco e Questão (v.06)",
  theme = bs_theme(bootswatch = "flatly", primary = "#1B365D"),
  
  sidebar = sidebar(
    width = 370,
    title = "Navegação do Questionário",
    
    selectInput(
      "bloco_sel",
      "1. Escolha o Bloco do Questionário:",
      choices = unique(catalogo_questoes$bloco),
      selected = "Bloco 03 — Atividade Produtiva"
    ),
    
    selectInput(
      "questao_sel",
      "2. Escolha a Questão:",
      choices = NULL
    ),
    
    hr(),
    
    h6("Filtros de Segmentação (Opcionais)", style = "font-weight: bold; color: #2D3748;"),
    
    checkboxGroupInput(
      "filtro_mei",
      "Situação MEI (4.1):",
      choices = unique(df$mei_label),
      selected = unique(df$mei_label)
    ),
    
    checkboxGroupInput(
      "filtro_cor",
      "Cor / Raça (2.2):",
      choices = unique(df$cor_raca),
      selected = unique(df$cor_raca)
    ),
    
    actionButton("resetar", "Restaurar Filtros", class = "btn-outline-secondary w-100")
  ),
  
  # Cabeçalho da questão ativa
  card(
    fill = FALSE,
    card_body(
      class = "py-2",
      layout_columns(
        col_widths = c(9, 3),
        div(
          span(class = "badge bg-secondary mb-1", textOutput("badge_bloco", inline = TRUE)),
          h4(textOutput("titulo_questao"), style = "color: #1B365D; font-weight: bold; margin-bottom: 4px;")
        ),
        div(
          style = "text-align: right; padding-top: 12px;",
          span(class = "badge bg-primary fs-6", textOutput("badge_n"))
        )
      )
    )
  ),
  
  # Área Principal (Exibe APENAS Gráfico ou Tabela conforme o tipo da questão)
  uiOutput("area_visualizacao_dinamica"),
  
  # Caixa condicional apenas quando houver respostas abertas em "Outro"
  uiOutput("area_texto_complementar")
)

# 6. Lógica Reativa (Servidor)
server <- function(input, output, session) {
  
  observeEvent(input$bloco_sel, {
    q_bloco <- catalogo_questoes %>% filter(bloco == input$bloco_sel)
    choices_vec <- setNames(q_bloco$id, q_bloco$titulo)
    updateSelectInput(session, "questao_sel", choices = choices_vec, selected = choices_vec[1])
  })
  
  observeEvent(input$resetar, {
    updateCheckboxGroupInput(session, "filtro_mei", selected = unique(df$mei_label))
    updateCheckboxGroupInput(session, "filtro_cor", selected = unique(df$cor_raca))
  })
  
  dados_filtrados <- reactive({
    df %>%
      filter(
        mei_label %in% input$filtro_mei,
        cor_raca %in% input$filtro_cor
      )
  })
  
  info_questao <- reactive({
    req(input$questao_sel)
    catalogo_questoes %>% filter(id == input$questao_sel) %>% slice(1)
  })
  
  output$badge_bloco <- renderText({ info_questao()$bloco })
  output$titulo_questao <- renderText({ info_questao()$titulo })
  output$badge_n <- renderText({ paste0("Amostra: ", nrow(dados_filtrados()), " artesãs") })
  
  # Layout dinâmico limpo: Gráfico único em tela cheia OU Tabela quando necessário
  output$area_visualizacao_dinamica <- renderUI({
    tipo <- info_questao()$tipo
    
    if (tipo %in% c("barras_simples", "barras_multipla", "likert_bloco")) {
      card(
        plotlyOutput("grafico_principal", height = "460px")
      )
    } else if (tipo == "numerica") {
      card(
        tableOutput("tabela_estatisticas"),
        plotlyOutput("grafico_numerico", height = "400px")
      )
    } else {
      card(
        card_header("Registros Textuais / Listagem Detalhada"),
        DTOutput("tabela_aberta_out")
      )
    }
  })
  
  # Área complementar apenas quando existir texto preenchido em "Outro"
  output$area_texto_complementar <- renderUI({
    q <- info_questao()
    req(!is.na(q$col_texto))
    d <- dados_filtrados()
    textos <- d %>%
      filter(!is.na(.data[[q$col_texto]]), .data[[q$col_texto]] != "NR") %>%
      select(Código = codigo, Bairro = bairro_limpo, `Especificação ("Outro")` = all_of(q$col_texto))
    
    if (nrow(textos) > 0) {
      card(
        card_header("Especificações abertas registradas em 'Outro'"),
        renderDT({
          datatable(textos, rownames = FALSE, options = list(pageLength = 5, dom = "t"))
        })
      )
    }
  })
  
  # Dados processados para gráficos categóricos
  dados_categoricos <- reactive({
    d <- dados_filtrados()
    req(nrow(d) > 0)
    q <- info_questao()
    
    if (q$tipo == "barras_simples") {
      d %>%
        mutate(valor_raw = ifelse(is.na(.data[[q$alvo]]), "NA (Pulada / Não se aplica)", as.character(.data[[q$alvo]]))) %>%
        count(valor_raw, name = "n") %>%
        mutate(
          categoria = traduzir_rotulos(valor_raw),
          pct = round(n / sum(n) * 100, 1)
        ) %>%
        arrange(desc(n))
      
    } else if (q$tipo == "barras_multipla") {
      cols <- d %>%
        select(starts_with(q$alvo)) %>%
        select(-ends_with("_texto"), -ends_with("_ns_nr"))
      
      cols %>%
        summarise(across(everything(), ~ sum(.x %in% c(1, "sim"), na.rm = TRUE))) %>%
        pivot_longer(everything(), names_to = "var", values_to = "n") %>%
        mutate(
          categoria = traduzir_rotulos(var),
          pct = round(n / nrow(d) * 100, 1)
        ) %>%
        arrange(desc(n))
    }
  })
  
  # Gráfico Principal (Barras Simples, Múltiplas ou Likert)
  output$grafico_principal <- renderPlotly({
    d <- dados_filtrados()
    req(nrow(d) > 0)
    q <- info_questao()
    
    if (q$tipo == "likert_bloco") {
      cols <- d %>% select(starts_with(q$alvo))
      df_likert <- cols %>%
        pivot_longer(everything(), names_to = "item_raw", values_to = "resp_raw") %>%
        filter(!is.na(resp_raw)) %>%
        mutate(
          item = traduzir_rotulos(item_raw),
          resp = recode(resp_raw,
                        "concordo" = "Concordo", "mais_menos" = "Mais ou menos", "discordo" = "Discordo",
                        "nenhuma" = "Nenhuma dificuldade", "alguma" = "Alguma dificuldade", "muita" = "Muita dificuldade"
          )
        ) %>%
        count(item, resp) %>%
        group_by(item) %>%
        mutate(pct = round(n / sum(n) * 100, 1))
      
      plot_ly(
        df_likert,
        x = ~pct, y = ~item, color = ~resp,
        colors = c("#2F855A", "#ECC94B", "#C53030", "#3182CE"),
        type = "bar", orientation = "h",
        text = ~paste0(n, " (", pct, "%)"), textposition = "inside"
      ) %>%
        layout(
          barmode = "stack",
          xaxis = list(title = "% das Respondentes", range = c(0, 100)),
          yaxis = list(title = ""),
          legend = list(orientation = "h", y = -0.18),
          margin = list(l = 260)
        )
      
    } else {
      res <- dados_categoricos() %>% filter(n > 0)
      req(nrow(res) > 0)
      
      plot_ly(
        res,
        x = ~n, y = ~reorder(categoria, n),
        type = "bar", orientation = "h",
        marker = list(color = "#2B6CB0"),
        text = ~paste0(n, " (", pct, "%)"),
        textposition = "outside"
      ) %>%
        layout(
          xaxis = list(title = "Número de Artesãs", range = c(0, max(res$n) * 1.22)),
          yaxis = list(title = ""),
          margin = list(l = 240)
        )
    }
  })
  
  # Gráfico Numérico (Boxplot + Histograma)
  output$grafico_numerico <- renderPlotly({
    d <- dados_filtrados()
    q <- info_questao()
    vals <- d[[q$alvo]]
    vals <- vals[!is.na(vals)]
    req(length(vals) > 0)
    
    p_hist <- plot_ly(x = ~vals, type = "histogram", marker = list(color = "#2B6CB0", line = list(color = "white", width = 1))) %>%
      layout(yaxis = list(title = "Contagem"))
    
    p_box <- plot_ly(x = ~vals, type = "box", marker = list(color = "#2F855A"), line = list(color = "#2F855A"))
    
    subplot(p_box, p_hist, nrows = 2, shareX = TRUE, heights = c(0.28, 0.72)) %>%
      layout(showlegend = FALSE, xaxis = list(title = q$titulo))
  })
  
  # Quadro compacto de resumo estatístico (apenas para questões numéricas)
  output$tabela_estatisticas <- renderTable({
    d <- dados_filtrados()
    q <- info_questao()
    vals <- d[[q$alvo]]
    vals_validos <- vals[!is.na(vals)]
    req(length(vals_validos) > 0)
    
    tibble(
      `Válidos (n)` = length(vals_validos),
      `NS / NA` = sum(is.na(vals)),
      `Mínimo` = round(min(vals_validos), 1),
      `Mediana` = round(median(vals_validos), 1),
      `Média` = round(mean(vals_validos), 1),
      `Máximo` = round(max(vals_validos), 1)
    )
  })
  
  # Tabela Aberta (apenas para perguntas textuais/listagens)
  output$tabela_aberta_out <- renderDT({
    q <- info_questao()
    d <- dados_filtrados()
    
    tab <- d %>%
      select(
        Código = codigo,
        Bairro = bairro_limpo,
        Idade = idade,
        MEI = mei_label,
        `Resposta Registrada` = all_of(q$alvo)
      ) %>%
      filter(!is.na(`Resposta Registrada`), `Resposta Registrada` != "NR")
    
    datatable(
      tab,
      extensions = "Buttons",
      filter = "top",
      rownames = FALSE,
      options = list(
        pageLength = 12,
        dom = "Bfrtip",
        buttons = c("copy", "csv", "excel")
      )
    )
  })
}

# 7. Iniciar o Dashboard
shinyApp(ui = ui, server = server)