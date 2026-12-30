# Issues from the code review

1. [x] **High.** `StringCompareUtility.damerauLevenshtein` returns `-1` when a repeated letter is missing. `book`/`bok`, `see`/`se`, and `letter`/`leter` all do this. `FuzzyQuiz` treats only `1.0` as correct, so those answers are marked wrong while the running score increases by more than one point.

2. [x] **High.** `DictWordGenerator.genWords` draws until it has `count` unique words. If `-c` is larger than the filtered dictionary, that loop never finishes.

3. [x] **Medium.** A length filter that matches nothing, such as `-m 100`, calls `Random.nextInt(0)` and throws.

4. [x] **Medium.** `Quiz.runQuiz` calls `.max` on the word list. An empty list (`-c 0`) throws.

5. [x] **Medium.** `RandomWordGenerator` throws when `--minlength` is greater than `--maxlength`.

6. [x] **Medium.** The fuzzy quiz compares raw strings. The standard quiz uses `compareToIgnoreCase`. `Hello` against `hello` scores `0.8` and is marked close. Random words are generated in uppercase, so a lowercase answer fails only in fuzzy mode.

7. [x] **Medium.** `MorsePlayer` completes its `Promise` on the audio thread, then replaces that field. `completed()` reads the field with no synchronization. If `STOP` arrives after `clip.start()` returns and before `completed()` is read, the caller waits on the new promise. Normal words rarely hit this. An empty clip does.

8. [x] **Medium.** `--version` prints the English value with its quotation marks included, and `getImplementationVersion` is null under `sbt run`, so the line reads `morse-player v.null`. A missing package is a null dereference. The terminal and player are also constructed before the flag is handled.

9. [x] **Low.** Ctrl-C and Ctrl-D in a quiz throw JLine's `UserInterruptException` and `EndOfFileException` with no handler.

10. [x] **Low.** `--rate foo` throws `NumberFormatException`. An unknown flag is played as a word.

11. [x] **Low.** Characters missing from the Morse map are dropped silently. `toUpper` uses the default locale, so in a Turkish locale `i` becomes `İ` and is silent.

12. [x] **Low.** Dictionary and input-file `Source`s are never closed.

13. [x] **Low.** The German help text says `Eingabefdatei` instead of `Eingabedatei`.

14. [x] **Nit.** `FuzzyQuiz` allocates `decFmt` and never uses it. `--help` exits with status `1`.
