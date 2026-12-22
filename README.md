# Data Analytics App (Haskell)

University project (Politehnica University of Bucharest, Programming Paradigms): a Haskell app that analyses a real course's grade data, from messy source tables to final grades and exam statistics, through a small query language I built.

## The data problem

Grades came from four sources that didn't line up:

- lecture grades are keyed by **email**, while homework and exam grades are keyed by **name**
- some lecture entries have **no valid email**
- the email-to-name mapping, collected through a form, **contains typos**

## How I solved it

- **Typo correction with edit distance:** a Levenshtein distance function, written with dynamic programming over a lazy array, matches every misspelled name to the closest correct name before joining.
- **Joining on inconsistent keys:** after correction, the tables are joined step by step (email → name → homework → exam) into one table per student.
- **Missing data:** entries with no email are skipped, and empty grade cells count as zero.
- **Final grades:** a single pipeline reads the four CSV sources and outputs each student's homework, lecture, exam and total grade, applying the course's pass rules.

## What I built

- **CSV parsing and writing:** reads CSV text into a table and writes it back
- **Table operations:** projection, sorting, filtering, joins, vertical and horizontal union, cartesian product, row and value mapping
- **A query language:** an algebraic data type of table transformations, with an evaluator that runs a query on a table, and typed filter conditions (equal, less/greater than, in, not, field equality) for both numbers and text
- **Statistics:** exam grades from a formula, pass rate, average grade, per-question response summary and ranking
- **Graph queries:** a similarity graph linking students with similar lecture answers, built with the query language

## Concepts

Functional programming · algebraic data types · type classes · dynamic programming · data cleaning · joins on inconsistent keys · query evaluation
