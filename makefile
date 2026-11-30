# Makefile for territorios_negros project

.PHONY: all setup test clean

all:
	Rscript src/main.R

setup:
	Rscript src/utils/setup.R

test:
	Rscript tests/tests/run_tests.R

clean:
	rm -rf data/1_bronze/*
	rm -rf data/2_silver/*
	rm -rf data/3_gold/*
