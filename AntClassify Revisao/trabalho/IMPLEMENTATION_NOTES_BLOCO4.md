# Implementação controlada — Bloco 4

## Alterações
- `generic_db_internal.csv` e `generic_db_exported.csv` agora incluem `guild_status`, `guild_notes` e `foraging_strategy`.
- `Acanthoponera` e `Neocerapachys`: `guild = NA`, `guild_status = DataDeficient`.
- `Labidus` e `Neivamyrmex`: guilda trófica generalista; correição registrada separadamente em `foraging_strategy`.
- `Megalomyrmex`, `Basiceros` e `Rasopone`: observações registradas em `guild_notes`.
- `assign_guild_ants()` retorna status, notas e estratégia de forrageamento e exclui guildas não atribuídas dos gráficos de proporção.
- Testes de regressão adicionados.

## Importante: objetos R compilados
Este ambiente não dispõe de R, portanto `data/generic_db.rda` e `R/sysdata.rda` não puderam ser regenerados aqui. Execute `source("data-raw/update_generic_db.R")` a partir da raiz do pacote em R antes de instalar/construir o pacote. O script atualiza os dois objetos preservando os demais dados internos. Não considere o pacote pronto para instalação antes dessa etapa e da execução de `R CMD check`.
