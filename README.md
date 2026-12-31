
# RouteLab — Otimizador de Rotas 

<p align="justify">

## Apresentação e visão geral
Aplicação interativa em R e Shiny (`Simulador_de_Rotas.R`) desenvolvida para simular e comparar sequências de rotas a partir de dados inteiramente fictícios. O projeto contrasta a sequência inicial de cadastro («Antes») com uma ordem reorganizada («Depois») para apoiar a leitura operacional e financeira de cenários de transporte.


## Demonstração 

▶ Assistir ao vídeo de demonstração (MP4)

https://github.com/user-attachments/assets/79c5d0e1-e338-4092-ac5c-fd90170308c0

## Problema de negócio abordado

A ordenação de paragens por ordem de cadastro, sem critério espacial ou de capacidade, tende a gerar trajetos redundantes e maior quilometragem diária. Em operações recorrentes, essa ineficiência eleva o consumo de combustível e o custo operacional estimado por frota.

## Objetivo da solução

Disponibilizar um painel comparativo que agrupe alunos por autocarro dentro de uma capacidade definida, reorganize a sequência de visitas de cada veículo e apresente o impacto em distância, ocupação e estimativa económica mensal.

## Metodologia e abordagem analítica

O script gera cenários sintéticos em torno de uma unidade de origem/destino (`ESCOLA`), cria centros fictícios de bairros, aplica agrupamento com *k-means* (`nstart = 20`) e executa uma alocação capacitada que atribui cada aluno ao centro mais próximo com vagas disponíveis. A ordem inicial corresponde à sequência de cadastro dentro de cada autocarro.

Para reordenar as paragens de cada veículo, a função `otimizar_ordem()` constrói uma matriz euclidiana apenas para a heurística inicial de vizinho mais próximo e aplica melhorias locais por troca 2-opt (até 100 iterações). A avaliação final da distância de cada rota utiliza a fórmula de Haversine (`haversine_km()`), somando os trechos entre a escola, os alunos e o regresso.

## Funcionalidades implementadas

* **Barra lateral de controlo:** sliders para quantidade de alunos, autocarros e capacidade, semente do cenário, custo por quilómetro, dias de operação no mês, filtro por autocarro em destaque e botão para gerar e otimizar.


* **Mapa & Rotas:** cartões de indicadores (distância inicial, otimizada, economia estimada e redução percentual), dois mapas `leaflet` lado a lado (`01 | ANTES` e `02 | DEPOIS`) com controlo de camadas e notas de interpretação.


* **Comparativo da Frota:** gráficos `ggplot2` de distância por autocarro e ocupação percentual, tabela de resultado económico (diário e mensal) e premissas do cálculo.


* **Ordem de Embarque:** tabela interativa `DT` com filtros por coluna, botões de cópia/CSV/Excel e exportação direta via `downloadHandler` (`RouteLab_comparacao_<data>.csv`).



## Tecnologias e pacotes utilizados

* `shiny` e `bslib` (Bootstrap 5, tema `zephyr`, fonte `Inter`)


* `leaflet` e `bsicons`


* `dplyr` e `tidyr`


* `DT`, `ggplot2` e `scales`



## Aplicações práticas e apoio à tomada de decisão

A aplicação serve para demonstrações técnicas, testes de sensibilidade de capacidade da frota e discussão inicial sobre custo por quilómetro e dias de operação. Como **potenciais aplicações** (não implementadas no código), podem ser consideradas a integração com redes viárias reais, restrições de janelas horárias, tempos de embarque e exportação consolidada de relatórios executivos.

## Como executar o projeto

Abra `Simulador_de_Rotas.R` num ambiente R com os pacotes listados instalados e execute o ficheiro para iniciar `shinyApp(ui = ui, server = server)`. O código não inclui comandos de instalação automática nem especifica versão mínima de R.

## Limitações e premissas metodológicas

Todas as coordenadas de alunos, bairros e resultados são fictícios, e as distâncias usam Haversine (linha reta), não substituindo roteirização por ruas, trânsito, relevo, manutenção ou custos fixos. A economia mensal é uma estimativa didática obtida por `economia diária (km) × custo por km × dias de operação`.

</p>
