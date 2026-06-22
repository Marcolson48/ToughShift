This repo contains all of the files necessary to replicate the analyses for "Tough Shift: The Temporal Dynamics of Police Discretion" By Marc Olson and Ian T. Adams (https://doi.org/10.21428/cb6ab371.9edfff8f)

The raw data pulled directly from Phoenix Police Department's webiste is in in the data folder.

For complete reproduction of all analyses, scripts should be run in number order, from 01 to 09.

The main findings are reproduced in script 02, and figures and tables for the main manuscript are reproduced in script 03

Script 02 is an iterative analysis procedure in which the random assignment of ambiguous citations are randomly assigned and full models are run 1000 times

This process takes ~6 hours. To bypass this, users can skip to 03, which will read in the pre-run iterations used in the manuscript, reproducing the figures without the lengthy iterative procedure.

Script 06 operates in the same way with 1000 iterations.

To bypass this, users can skip to 08 and 09, where the pre-run iterations used in the manuscript will be read in to reproduce the figures.

The full reruns will overwrite these pre-run iterations, and then produce the figures and tables.

Any inquiries can be directed to the corresponding author, Marc Olson (mcolson@email.sc.edu)