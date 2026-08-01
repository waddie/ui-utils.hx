;; Copyright (C) 2026 Tom Waddington
;; SPDX-License-Identifier: MIT

;;; test-line-edit.scm - unit tests for line-edit.scm
;;;
;;; Run in file mode: steel tests/test-line-edit.scm

(require "steel-test/test.scm")
(require "../line-edit.scm")

(deftest motions
  (testing "line-move-char"
    (is (= 2 (line-move-char "abcd" 1 1)) "forward a character")
    (is (= 0 (line-move-char "abcd" 1 -1)) "back a character")
    (is (= 4 (line-move-char "abcd" 4 1)) "forward stops at the end")
    (is (= 0 (line-move-char "abcd" 0 -1)) "back stops at the start")
    (is (= 3 (line-move-char "abcd" 99 -1)) "a caret past the end is clamped before it moves")
    (is (= 0 (line-move-char "" 0 1)) "an empty line has one position"))

  (testing "line-boundary"
    (is (= 0 (line-boundary "abcd" 'start)) "start of line")
    (is (= 4 (line-boundary "abcd" 'end)) "end of line")
    (is (= 0 (line-boundary "" 'end)) "end of an empty line"))

  (testing "line-move-word back"
    (is (= 4 (line-move-word "foo bar" 7 'back)) "from the end to the last word")
    (is (= 4 (line-move-word "foo bar" 5 'back)) "from mid-word to its start")
    (is (= 0 (line-move-word "foo bar" 4 'back)) "from a word start to the one before")
    (is (= 3 (line-move-word "aa bb cc" 6 'back)) "over one separator")
    (is (= 0 (line-move-word "foo" 3 'back)) "with no separator, the line start")
    (is (= 0 (line-move-word "foo" 0 'back)) "at the start, nowhere to go")
    ;; Helix reads the caret as one earlier at the end of the line, which skips
    ;; a one-character last word. This does not.
    (is (= 4 (line-move-word "foo b" 5 'back)) "a one-character word at the end"))

  (testing "line-move-word forward"
    (is (= 4 (line-move-word "foo bar" 0 'forward)) "to the next word")
    (is (= 7 (line-move-word "foo bar" 4 'forward)) "the last word ends at the line end")
    (is (= 7 (line-move-word "foo bar" 7 'forward)) "at the end, nowhere to go")
    (is (= 5 (line-move-word "aa   bb" 0 'forward)) "over a run of separators"))

  (testing "a slash separates words, as it does in a Helix prompt"
    (is (= 4 (line-move-word "src/lib" 7 'back)) "back over a slash")
    (is (= 4 (line-move-word "src/lib" 0 'forward)) "forward over a slash")))

(deftest edits
  (testing "line-insert"
    (is (equal? (cons "abXcd" 3) (line-insert "abcd" 2 #\X)) "into the middle")
    (is (equal? (cons "Xabcd" 1) (line-insert "abcd" 0 #\X)) "at the start")
    (is (equal? (cons "abcdX" 5) (line-insert "abcd" 4 #\X)) "at the end")
    (is (equal? (cons "X" 1) (line-insert "" 0 #\X)) "into an empty line"))

  (testing "line-delete-back"
    (is (equal? (cons "acd" 1) (line-delete-back "abcd" 2)) "the character before the caret")
    (is (equal? (cons "abcd" 0) (line-delete-back "abcd" 0)) "at the start, a no-op")
    (is (equal? (cons "abc" 3) (line-delete-back "abcd" 4)) "at the end"))

  (testing "line-delete-forward"
    (is (equal? (cons "abd" 2) (line-delete-forward "abcd" 2)) "the character at the caret")
    (is (equal? (cons "abcd" 4) (line-delete-forward "abcd" 4)) "at the end, a no-op")
    (is (equal? (cons "bcd" 0) (line-delete-forward "abcd" 0)) "at the start"))

  (testing "line-delete-word-back"
    (is (equal? (cons "foo " 4) (line-delete-word-back "foo bar" 7)) "the word before the caret")
    (is (equal? (cons "foo r" 4) (line-delete-word-back "foo bar" 6)) "part of a word")
    (is (equal? (cons "bar" 0) (line-delete-word-back "foo bar" 4)) "back to the line start")
    (is (equal? (cons "abcd" 0) (line-delete-word-back "abcd" 0)) "at the start, a no-op"))

  (testing "line-delete-word-forward"
    (is (equal? (cons "foo " 4) (line-delete-word-forward "foo bar" 4)) "the last word")
    (is (equal? (cons "bar" 0) (line-delete-word-forward "foo bar" 0)) "the word and its separator")
    (is (equal? (cons "foo bar" 7) (line-delete-word-forward "foo bar" 7)) "at the end, a no-op"))

  (testing "line-kill-to-end"
    (is (equal? (cons "ab" 2) (line-kill-to-end "abcd" 2)) "from the caret")
    (is (equal? (cons "" 0) (line-kill-to-end "abcd" 0)) "the whole line")
    (is (equal? (cons "abcd" 4) (line-kill-to-end "abcd" 4)) "at the end, a no-op")))

(deftest window
  (testing "a line shorter than the field does not scroll"
    (is (equal? (cons "abcd" 4) (line-window "abcd" 4 10)) "caret past the last character")
    (is (equal? (cons "abcd" 2) (line-window "abcd" 2 10)) "caret in the middle"))

  (testing "a line longer than the field keeps the caret in view"
    ;; The cursor block needs the column after the text, so a caret at the end
    ;; of a full field shows one character fewer.
    (is (equal? (cons "def" 3) (line-window "abcdef" 6 4)) "at the end, the tail")
    (is (equal? (cons "abcd" 3) (line-window "abcdef" 3 4)) "mid-line, at the last column")
    (is (equal? (cons "abcd" 0) (line-window "abcdef" 0 4)) "back at the start, no offset"))

  (testing "a field with no room"
    (is (equal? (cons "" 0) (line-window "abcd" 2 0)) "zero width")
    (is (equal? (cons "" 0) (line-window "abcd" 2 -1)) "negative width")))

(run-tests!)
