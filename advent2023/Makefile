.PHONY: day test build run fmt

# Scaffold a new day:  make day DAY=13
day:
	@if [ -z "$(DAY)" ]; then echo "usage: make day DAY=<n>"; exit 1; fi
	@./scripts/new-day.sh $(DAY)

# Run tests. With DAY=N, only that day's testList runs.
#   make test            -> all tests
#   make test DAY=11     -> only Day 11
ifdef DAY
TEST_FILTER := -- --filter "All Days.Day $(shell printf '%02d' $(DAY))"
else
TEST_FILTER :=
endif

test:
	dotnet run --project tests $(TEST_FILTER)

build:
	dotnet build

run:
	dotnet run --project src

fmt:
	dotnet fantomas src tests
