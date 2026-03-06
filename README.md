# Dayflow (Haskell CLI)

Um app de terminal feito em Haskell para uso real no dia a dia: voce captura tarefas rapido, prioriza, acompanha o que vence hoje e mede consistencia com streak.

## O que ele faz

- Cadastro de tarefas com prioridade (`1` a `4`)
- Data limite opcional (`--due AAAA-MM-DD`)
- Lista filtrada (`open`, `done`, `all`)
- Concluir e remover tarefa por ID
- Painel diario com top prioridades, overdue e streak
- Estatisticas de conclusao
- Persistencia local em `~/.dayflow.db`

## Como rodar

### 1) Compilar

```bash
ghc -O2 Main.hs -o dayflow
```

### 2) Usar

```bash
./dayflow help
./dayflow add 4 --due 2026-03-08 "Fechar proposta do cliente"
./dayflow add 2 "Comprar cafe"
./dayflow list open
./dayflow done 1
./dayflow today
./dayflow stats
```

No Windows PowerShell, pode usar:

```powershell
.\dayflow.exe help
```

## Ideias para evoluir

- Sincronizar com Google Calendar
- Adicionar tags e projetos
- Notificacao desktop para tarefas criticas
- Modo pomodoro integrado
