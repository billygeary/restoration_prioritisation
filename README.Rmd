---
title: "README"
output: html_document
date: "2026-11-30"
---

## README

This repository hosts code for running a prioritisation of restoration effort across Australia to reduce the amount of degraded habitat for threatened species. It uses the conservation planning software Zonation and its retention function.

This repo is in active development and subject to considerable change.

## Scripts

**1_Make NVIS veg extent.R**: This script identifies the degraded parts of Australia to be prioritised within. Currently it identifies native and non-native (cleared) vegetation using NVIS. This can be swapped to any approach (e.g. Global Ecosystem Typology).

**2_Make feature layers.R:** This script uses the SNES species range maps to develop species-specific feature layers to be input in the prioritsation. This includes identifying what part of each species range is intact and degraded.

**2_Run Zonation.R**: This script uses some modified functions from the package ZonationR to generate the key zonation input files and then call Zonation from R to run the prioritisation. Assumes Zonation 5 is installed on the local machine.
