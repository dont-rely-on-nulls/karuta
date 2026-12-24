;; Translated and adapted from https://github.com/elixir-lang/elixir/blob/v1.20.5/lib/elixir/lib/string.ex

(defmodule kstring
  (export
    (at 2)
    (bag-distance 2)
    (byte-slice 3)
    (capitalize 1) (capitalize 2)
    (chunk 2)
    (codepoints 1)
    (contains? 2)
    (count 2)
    (downcase 1) (downcase 2)
    (duplicate 2)
    (ends-with? 2)
    (equivalent? 2)
    (first 1)
    (graphemes 1)
    (jaro-distance 2)
    (last 1)
    (length 1)
    (match? 2)
    (myers-difference 2)
    (next-codepoint 1)
    (next-grapheme 1)
    (next-grapheme-size 1)
    (normalize 2)
    (pad-leading 2) (pad-leading 3)
    (pad-trailing 2) (pad-trailing 3)
    (printable? 1) (printable? 2)
    (replace 3) (replace 4)
    (replace-invalid 1) (replace-invalid 2)
    (replace-leading 3)
    (replace-prefix 3)
    (replace-suffix 3)
    (replace-trailing 3)
    (reverse 1)
    (slice 2) (slice 3)
    (split 1) (split 2) (split 3)
    (split-at 2)
    (splitter 2) (splitter 3)
    (starts-with? 2)
    (to-atom 1)
    (to-charlist 1)
    (to-existing-atom 1)
    (to-float 1)
    (to-integer 1) (to-integer 2)
    (trim 1) (trim 2)
    (trim-leading 1) (trim-leading 2)
    (trim-trailing 1) (trim-trailing 2)
    (upcase 1) (upcase 2)
    (valid? 1) (valid? 2))
  (export-type (t 0) (codepoint 0) (grapheme 0) (pattern 0) (regex 0)
               (case-mode 0) (split-opts 0) (splitter-opts 0)
               (replace-opts 0) (lazy-list 0) (slice-range 0))
  (import
    (from proplists (get_value 3))
    (from string (jaro_similarity 2) (lowercase 1) (titlecase 1) (uppercase 1))
    (from unicode (characters_to_binary 1) (characters_to_list 1))
    (rename unicode_util ((gc 1) next-gc) ((lookup 1) char-info))
    (rename binary
      ((at 2) byte-at)
      ((compile_pattern 1) compile-pattern)
      ((copy 2) binary-copy)
      ((match 2) binary-match)
      ((matches 2) binary-matches)
      ((replace 4) binary-replace)
      ((split 2) binary-split)
      ((split 3) binary-split))
    (rename lists
      ((any 2) any?)
      ((map 2) map-list)
      ((member 2) member?)
      ((nth 2) nth)
      ((nthtail 2) nth-tail)
      ((reverse 1) reverse-list)
      ((sum 1) sum))
    (rename maps
      ((fold 3) map-fold)
      ((get 3) map-value)
      ((update_with 4) map-update-with))))

(deftype (t) (binary))
(deftype (codepoint) (t))
(deftype (grapheme) (t))
(deftype (pattern) (UNION (t) (list (t)) (call 'binary 'cp)))
(deftype (regex) (call 're 'mp))
(deftype (case-mode) (UNION 'default 'ascii 'greek 'turkic))
(deftype (split-opts) (list (UNION (atom) (tuple (atom) (any)))))
(deftype (splitter-opts) (list (UNION 'trim (tuple 'trim (boolean)))))
(deftype (replace-opts) (list (UNION 'global (tuple 'global (boolean)))))
(deftype (lazy-list) (lambda () (any)))
(deftype (slice-range)
  (UNION (tuple (integer) (integer))
         (tuple (integer) (integer) (pos_integer))))

(defmacro between? (x low high)
  `(andalso (>= ,x ,low) (=< ,x ,high)))

(defmacro ascii-no-cr? (byte)
  `(andalso (=< ,byte 127) (=/= ,byte 13)))

(defmacro ascii-no-cr-swar? (word)
  `(andalso (=:= (band ,word #x80808080808080) 0)
            (=:= (band (- (bxor ,word #x0D0D0D0D0D0D0D) #x01010101010101)
                       #x80808080808080)
                 0)))

(defspec (printable? 1)
  ([(t)] (boolean)))

(defun printable? (string)
  (printable? string 'infinity))

(defspec (printable? 2)
  ([(t) (UNION (non_neg_integer) 'infinity)] (boolean)))

(defun printable?
  ([string character-limit]
   (when (is_binary string)
         (orelse (=:= character-limit 'infinity)
                 (andalso (is_integer character-limit)
                          (>= character-limit 0))))
   (all-printable? string character-limit)))

(defun all-printable?
  ([_ 0] 'true)
  ([#"" _] 'true)
  ([(binary (char utf8) (rest binary)) character-limit]
   (if (printable-char? char)
     (all-printable? rest (decrement character-limit))
     'false))
  ([_ _] 'false))

(defun printable-char? (char)
  (orelse (between? char #x20 #x7E)
          (between? char 7 13)
          (=:= char 27)
          (=:= char 127)
          (between? char #xA0 #xD7FF)
          (between? char #xE000 #xFFFD)
          (between? char #x10000 #x10FFFF)))

(defun decrement
  (['infinity] 'infinity)
  ([character-limit] (- character-limit 1)))

(defspec (split 1)
  ([(t)] (list (t))))

(defun split (string)
  (binary-split string (breaking-whitespace) '(global trim_all)))

(defun breaking-whitespace ()
  (lc ((<- char '(#x0009 #x000A #x000B #x000C #x000D #x0020 #x0085 #x1680
                  #x2000 #x2001 #x2002 #x2003 #x2004 #x2005 #x2006 #x2008
                  #x2009 #x200A #x2028 #x2029 #x205F #x3000)))
    (binary (char utf8))))

(defun whitespace? (char)
  (orelse (between? char #x0009 #x000D)
          (=:= char #x0020)
          (=:= char #x0085)
          (=:= char #x00A0)
          (=:= char #x1680)
          (between? char #x2000 #x200A)
          (=:= char #x2028)
          (=:= char #x2029)
          (=:= char #x202F)
          (=:= char #x205F)
          (=:= char #x3000)))

(defspec (split 2)
  ([(t) (UNION (pattern) (regex))] (list (t))))

(defun split (string pattern)
  (split string pattern '()))

(defspec (split 3)
  ([(t) (UNION (pattern) (regex)) (split-opts)] (list (t))))

(defun split
  ([string (= (tuple 're_pattern _ _ _ _) regex) options]
   (when (is_binary string) (is_list options))
   (regex-split regex string options))
  ([string #"" options]
   (when (is_binary string) (is_list options))
   (let ((index (parts-to-index (get_value 'parts options 'infinity)))
         (trim (get_value 'trim options 'false)))
     (if (andalso (=:= trim 'false) (=/= index 1))
       (cons #"" (split-empty string trim (- index 1)))
       (split-empty string trim index))))
  ([string () options]
   (when (is_binary string) (is_list options))
   (if (andalso (=:= string #"") (get_value 'trim options 'false))
     '()
     (list string)))
  ([string pattern options]
   (when (is_binary string) (is_list options))
   (let ((parts (get_value 'parts options 'infinity))
         (trim (get_value 'trim options 'false)))
     (case (tuple parts trim)
       ((tuple 'infinity 'false)
        (binary-split string pattern '(global)))
       ((tuple 'infinity 'true)
        (binary-split string pattern '(global trim_all)))
       ((tuple 2 'false)
        (binary-split string pattern))
       (_
        (split-each string
                    (maybe-compile-pattern pattern)
                    trim
                    (parts-to-index parts)))))))

(defun parts-to-index
  (['infinity] 0)
  ([n] (when (is_integer n) (> n 0)) n))

(defun split-empty
  ([#"" 'true 1] '())
  ([string _ 1] (list (to-binary string)))
  ([string trim count]
   (case (next-gc string)
     ((list gc)
      (cons (to-binary gc) (split-empty #"" trim 1)))
     ((cons gc rest)
      (cons (to-binary gc) (split-empty rest trim (- count 1))))
     (()
      (split-empty #"" trim 1))
     ((tuple 'error (binary byte (rest binary)))
      (cons (binary byte) (split-empty rest trim (- count 1)))))))

(defun split-each
  ([#"" _ 'true 1] '())
  ([string _ _ 1] (when (is_binary string)) (list string))
  ([string pattern trim count]
   (case (next-part string pattern trim)
     ((tuple head tail)
      (cons head (split-each tail pattern trim (- count 1))))
     ('undefined '()))))

(defspec (splitter 2)
  ([(t) (pattern)] (lazy-list)))

(defun splitter (string pattern)
  (splitter string pattern '()))

(defspec (splitter 3)
  ([(t) (pattern) (splitter-opts)] (lazy-list)))

(defun splitter
  ([string #"" options]
   (when (is_binary string) (is_list options))
   (if (get_value 'trim options 'false)
     (unfold string (lambda (state) (next-grapheme state)))
     (unfold 'match (lambda (state) (next-empty-part state string)))))
  ([string () options]
   (when (is_binary string) (is_list options))
   (if (andalso (=:= string #"") (get_value 'trim options 'false))
     (lambda () '())
     (lambda () (cons string (lambda () '())))))
  ([string pattern options]
   (when (is_binary string) (is_list options))
   (let ((compiled (maybe-compile-pattern pattern))
         (trim (get_value 'trim options 'false)))
     (unfold string (lambda (state) (next-part state compiled trim))))))

(defun unfold (state next)
  (lambda ()
    (case (funcall next state)
      ('undefined '())
      ((tuple value new-state) (cons value (unfold new-state next))))))

(defun next-empty-part
  (['match string] (tuple #"" string))
  (['nomatch _] 'undefined)
  ([#"" _] (tuple #"" 'nomatch))
  ([string _] (next-grapheme string)))

(defun next-part
  (['nomatch _ _] 'undefined)
  ([#"" _ 'false] (tuple #"" 'nomatch))
  ([#"" _ 'true] 'undefined)
  ([string pattern trim]
   (case (binary-split string pattern)
     ((list #"" second) (when (=:= trim 'true))
      (next-part second pattern trim))
     ((list first second) (tuple first second))
     ((list first) (tuple first 'nomatch)))))

(defun maybe-compile-pattern
  ([pattern] (when (is_tuple pattern)) pattern)
  ([pattern] (compile-pattern pattern)))

(defspec (split-at 2)
  ([(t) (integer)] (tuple (t) (t))))

(defun split-at
  ([string position]
   (when (is_binary string) (is_integer position) (>= position 0))
   (split-at-position string position))
  ([string position]
   (when (is_binary string) (is_integer position) (< position 0))
   (let ((from-start (+ (grapheme-count string 0) position)))
     (if (>= from-start 0)
       (split-at-position string from-start)
       (tuple #"" string)))))

(defun split-at-position (string position)
  (let* ((remaining (byte-size-remaining-at string position))
         (start (- (byte_size string) remaining)))
    (tuple (binary_part string 0 start)
           (binary_part string start remaining))))

(defspec (count 2)
  ([(t) (UNION (pattern) (regex))] (non_neg_integer)))

(defun count
  ([string #""] (+ (grapheme-count string 0) 1))
  ([_ ()] 0)
  ([string (= (tuple 're_pattern _ _ _ _) regex)]
   (case (regex-run regex string '(global #(capture all index)))
     ('nomatch 0)
     ((tuple 'match matches) (erlang:length matches))))
  ([string pattern]
   (erlang:length (binary-matches string pattern))))

(defspec (equivalent? 2)
  ([(t) (t)] (boolean)))

(defun equivalent?
  ([string1 string2] (when (is_binary string1) (is_binary string2))
   (=:= (normalize string1 'nfd) (normalize string2 'nfd))))

(defspec (normalize 2)
  ([(t) (UNION 'nfd 'nfc 'nfkd 'nfkc)] (t)))

(defun normalize
  ([string 'nfd] (when (is_binary string))
   (normalize-with string (function unicode characters_to_nfd_binary 1)))
  ([string 'nfc] (when (is_binary string))
   (normalize-with string (function unicode characters_to_nfc_binary 1)))
  ([string 'nfkd] (when (is_binary string))
   (normalize-with string (function unicode characters_to_nfkd_binary 1)))
  ([string 'nfkc] (when (is_binary string))
   (normalize-with string (function unicode characters_to_nfkc_binary 1))))

(defun normalize-with (string normalizer)
  (case (funcall normalizer string)
    (result (when (is_binary result)) result)
    ((tuple 'error good (binary head (rest binary)))
     (iolist_to_binary (list good head (normalize-with rest normalizer))))))

(defspec (upcase 1)
  ([(t)] (t)))

(defun upcase (string)
  (upcase string 'default))

(defspec (upcase 2)
  ([(t) (case-mode)] (t)))

(defun upcase
  ([#"" _] #"")
  ([string 'ascii] (when (is_binary string))
   (iolist_to_binary (upcase-ascii string)))
  ([string mode]
   (when (is_binary string)
         (orelse (=:= mode 'default) (=:= mode 'greek) (=:= mode 'turkic)))
   (upcase-unicode string '() mode)))

(defun upcase-ascii
  ([(binary char (rest binary))] (when (between? char #\a #\z))
   (cons (- char 32) (upcase-ascii rest)))
  ([(binary char (rest binary))]
   (cons char (upcase-ascii rest)))
  ([#""] '()))

(defun upcase-unicode
  ([(binary #\i (rest binary)) acc 'turkic]
   (upcase-unicode rest (cons (binary (#x0130 utf8)) acc) 'turkic))
  ([(binary (char utf8) (rest binary)) acc mode]
   (upcase-unicode rest
                   (cons (characters_to_binary (uppercase (list char))) acc)
                   mode))
  ([(binary byte (rest binary)) acc mode]
   (upcase-unicode rest (cons byte acc) mode))
  ([#"" acc _]
   (iolist_to_binary (reverse-list acc))))

(defspec (downcase 1)
  ([(t)] (t)))

(defun downcase (string)
  (downcase string 'default))

(defspec (downcase 2)
  ([(t) (case-mode)] (t)))

(defun downcase
  ([#"" _] #"")
  ([string 'ascii] (when (is_binary string))
   (iolist_to_binary (downcase-ascii string)))
  ([string 'greek] (when (is_binary string))
   (downcase-greek string 'false))
  ([string mode]
   (when (is_binary string)
         (orelse (=:= mode 'default) (=:= mode 'turkic)))
   (downcase-unicode string '() mode)))

(defun downcase-ascii
  ([(binary char (rest binary))] (when (between? char #\A #\Z))
   (cons (+ char 32) (downcase-ascii rest)))
  ([(binary char (rest binary))]
   (cons char (downcase-ascii rest)))
  ([#""] '()))

(defun downcase-greek (string cased-before)
  (downcase-unicode (greek-final-sigma string '() cased-before) '() 'default))

(defun downcase-unicode
  ([(binary (#x0130 utf8) (rest binary)) acc 'turkic]
   (downcase-unicode rest (cons #\i acc) 'turkic))
  ([(binary #\I (#x0307 utf8) (rest binary)) acc 'turkic]
   (downcase-unicode rest (cons #\i acc) 'turkic))
  ([(binary #\I (rest binary)) acc 'turkic]
   (downcase-unicode rest (cons (binary (#x0131 utf8)) acc) 'turkic))
  ([(binary (char utf8) (rest binary)) acc mode]
   (downcase-unicode rest
                     (cons (characters_to_binary (lowercase (list char))) acc)
                     mode))
  ([(binary byte (rest binary)) acc mode]
   (downcase-unicode rest (cons byte acc) mode))
  ([#"" acc _]
   (iolist_to_binary (reverse-list acc))))

(defun greek-final-sigma (string acc cased-before)
  (case (binary-match string (binary (#x03A3 utf8)))
    ((tuple index width)
     (let* ((before (binary_part string 0 index))
            (start (+ index width))
            (rest (binary_part string start (- (byte_size string) start)))
            (sigma (if (andalso (cased-context before cased-before)
                                (not (cased-letter-next? rest)))
                     (binary (#x03C2 utf8))
                     (binary (#x03C3 utf8)))))
       (greek-final-sigma rest (cons sigma (cons before acc)) 'true)))
    ('nomatch
     (iolist_to_binary (reverse-list (cons string acc))))))

(defun cased-letter-next?
  ([(binary (char utf8) (rest binary))]
   (case (case-context char)
     ('ignorable (cased-letter-next? rest))
     ('cased 'true)
     ('other 'false)))
  ([_] 'false))

(defun cased-context
  ([(binary (char utf8) (rest binary)) cased-before]
   (case (case-context char)
     ('ignorable (cased-context rest cased-before))
     ('cased (cased-context rest 'true))
     ('other (cased-context rest 'false))))
  ([(binary _ (rest binary)) _]
   (cased-context rest 'false))
  ([#"" cased-before] cased-before))

(defun case-context (char)
  (if (case-ignorable? char)
    'ignorable
    (case (map-value 'category (char-info char) 'undefined)
      ((tuple 'mark 'non_spacing) 'ignorable)
      ((tuple 'mark 'enclosing) 'ignorable)
      ((tuple 'other 'format) 'ignorable)
      ((tuple 'letter 'modifier) 'ignorable)
      ((tuple 'symbol 'modifier) 'ignorable)
      ((tuple 'letter 'lowercase) 'cased)
      ((tuple 'letter 'titlecase) 'cased)
      ((tuple 'letter 'uppercase) 'cased)
      (_ (if (other-cased? char) 'cased 'other)))))

(defun case-ignorable? (char)
  (member? char '(#x0027 #x002E #x003A #x00B7 #x0387 #x055F #x05F4 #x2018
                  #x2019 #x2024 #x2027 #xFE13 #xFE52 #xFE55 #xFF07 #xFF0E
                  #xFF1A)))

(defun other-cased? (char)
  (orelse (=:= char #x00AA)
          (=:= char #x00BA)
          (between? char #x2160 #x217F)
          (between? char #x24B6 #x24E9)
          (between? char #x1F130 #x1F149)
          (between? char #x1F150 #x1F169)
          (between? char #x1F170 #x1F189)))

(defspec (capitalize 1)
  ([(t)] (t)))

(defun capitalize (string)
  (capitalize string 'default))

(defspec (capitalize 2)
  ([(t) (case-mode)] (t)))

(defun capitalize
  ([(binary char (rest binary)) 'ascii]
   (let ((first (if (between? char #\a #\z) (- char 32) char)))
     (concat (binary first) (downcase rest 'ascii))))
  ([(binary #\i (rest binary)) mode]
   (concat (if (=:= mode 'turkic) (binary (#x0130 utf8)) #"I")
           (downcase-after-capitalize rest mode #\i)))
  ([string mode] (when (is_binary string))
   (case (next-gc string)
     ((cons gc rest)
      (concat (to-binary (titlecase (list gc)))
              (downcase-after-capitalize (to-binary rest) mode gc)))
     (() #"")
     ((tuple 'error (binary byte (rest binary)))
      (concat (binary byte) (downcase rest mode))))))

(defun downcase-after-capitalize
  ([rest 'greek gc]
   (downcase-greek rest (cased-context (to-binary gc) 'false)))
  ([rest mode _]
   (downcase rest mode)))

(defspec (replace-leading 3)
  ([(t) (t) (t)] (t)))

(defun replace-leading
  ([string match replacement]
   (when (is_binary string) (is_binary match) (is_binary replacement))
   (reject-empty-match match)
   (replace-leading-loop string match replacement 0)))

(defun replace-leading-loop (string match replacement acc)
  (if (starts-with-string? string match)
    (replace-leading-loop (drop-prefix string (byte_size match))
                          match
                          replacement
                          (+ acc 1))
    (concat (duplicate replacement acc) string)))

(defspec (replace-trailing 3)
  ([(t) (t) (t)] (t)))

(defun replace-trailing
  ([string match replacement]
   (when (is_binary string) (is_binary match) (is_binary replacement))
   (reject-empty-match match)
   (replace-trailing-loop string match replacement 0)))

(defun replace-trailing-loop (string match replacement acc)
  (if (ends-with-string? string match)
    (replace-trailing-loop (drop-suffix string (byte_size match))
                           match
                           replacement
                           (+ acc 1))
    (concat string (duplicate replacement acc))))

(defun reject-empty-match
  ([#""]
   (error (tuple 'badarg "cannot use an empty string as the match to replace")))
  ([_] 'ok))

(defspec (replace-prefix 3)
  ([(t) (t) (t)] (t)))

(defun replace-prefix
  ([string match replacement]
   (when (is_binary string) (is_binary match) (is_binary replacement))
   (if (starts-with-string? string match)
     (concat replacement (drop-prefix string (byte_size match)))
     string)))

(defspec (replace-suffix 3)
  ([(t) (t) (t)] (t)))

(defun replace-suffix
  ([string match replacement]
   (when (is_binary string) (is_binary match) (is_binary replacement))
   (if (ends-with-string? string match)
     (concat (drop-suffix string (byte_size match)) replacement)
     string)))

(defun drop-prefix (string width)
  (binary_part string width (- (byte_size string) width)))

(defun drop-suffix (string width)
  (binary_part string 0 (- (byte_size string) width)))

(defun concat
  ([#"" suffix] suffix)
  ([prefix #""] prefix)
  ([prefix suffix] (binary (prefix binary) (suffix binary))))

(defspec (trim-leading 1)
  ([(t)] (t)))

(defun trim-leading
  ([string] (when (is_binary string))
   (trim-leading-whitespace string)))

(defun trim-leading-whitespace
  ([(= (binary (char utf8) (rest binary)) string)]
   (if (whitespace? char)
     (trim-leading-whitespace rest)
     string))
  ([string] string))

(defspec (trim-leading 2)
  ([(t) (t)] (t)))

(defun trim-leading
  ([string to-trim] (when (is_binary string) (is_binary to-trim))
   (replace-leading string to-trim #"")))

(defspec (trim-trailing 1)
  ([(t)] (t)))

(defun trim-trailing
  ([string] (when (is_binary string))
   (trim-trailing-whitespace string (byte_size string))))

(defun trim-trailing-whitespace (string size)
  (case (trailing-whitespace-size string size 1)
    (0 (binary_part string 0 size))
    (width (trim-trailing-whitespace string (- size width)))))

(defun trailing-whitespace-size
  ([string size width] (when (=< width 3) (=< width size))
   (case (binary_part string (- size width) width)
     ((binary (char utf8))
      (if (whitespace? char) width 0))
     (_
      (trailing-whitespace-size string size (+ width 1)))))
  ([_ _ _] 0))

(defspec (trim-trailing 2)
  ([(t) (t)] (t)))

(defun trim-trailing
  ([string to-trim] (when (is_binary string) (is_binary to-trim))
   (replace-trailing string to-trim #"")))

(defspec (trim 1)
  ([(t)] (t)))

(defun trim
  ([string] (when (is_binary string))
   (trim-trailing (trim-leading string))))

(defspec (trim 2)
  ([(t) (t)] (t)))

(defun trim
  ([string to-trim] (when (is_binary string) (is_binary to-trim))
   (trim-trailing (trim-leading string to-trim) to-trim)))

(defspec (pad-leading 2)
  ([(t) (non_neg_integer)] (t)))

(defun pad-leading (string count)
  (pad-leading string count '(#" ")))

(defspec (pad-leading 3)
  ([(t) (non_neg_integer) (UNION (t) (list (t)))] (t)))

(defun pad-leading
  ([string count padding] (when (is_binary padding))
   (pad-leading string count (graphemes padding)))
  ([string count (= (cons _ _) padding)]
   (when (is_binary string) (is_integer count) (>= count 0))
   (pad 'leading string count padding)))

(defspec (pad-trailing 2)
  ([(t) (non_neg_integer)] (t)))

(defun pad-trailing (string count)
  (pad-trailing string count '(#" ")))

(defspec (pad-trailing 3)
  ([(t) (non_neg_integer) (UNION (t) (list (t)))] (t)))

(defun pad-trailing
  ([string count padding] (when (is_binary padding))
   (pad-trailing string count (graphemes padding)))
  ([string count (= (cons _ _) padding)]
   (when (is_binary string) (is_integer count) (>= count 0))
   (pad 'trailing string count padding)))

(defun pad (kind string count padding)
  (let ((string-length (grapheme-count string 0)))
    (if (>= string-length count)
      string
      (let ((filler (build-filler (- count string-length) padding padding 0 '())))
        (case kind
          ('leading (iolist_to_binary (list filler string)))
          ('trailing (iolist_to_binary (list string filler))))))))

(defun build-filler
  ([0 _ _ _ filler] filler)
  ([count source () size filler]
   (let ((rem-filler (build-filler (rem count size) source source 0 '()))
         (full-filler (duplicate (iolist_to_binary filler)
                                 (+ (div count size) 1))))
     (list full-filler rem-filler)))
  ([count source (cons elem rest) size filler] (when (is_binary elem))
   (build-filler (- count 1) source rest (+ size 1) (list filler elem)))
  ([_ _ (cons elem _) _ _]
   (error (tuple 'badarg
                 (tuple "expected a string padding element, got:" elem)))))

(defspec (replace 3)
  ([(t)
    (UNION (pattern) (regex))
    (UNION (t) (lambda ((t)) (iodata)))]
   (t)))

(defun replace (subject pattern replacement)
  (replace subject pattern replacement '()))

(defspec (replace 4)
  ([(t)
    (UNION (pattern) (regex))
    (UNION (t) (lambda ((t)) (iodata)))
    (replace-opts)]
   (t)))

(defun replace
  ([subject pattern replacement options]
   (when (is_binary subject)
         (orelse (is_binary replacement) (is_function replacement 1))
         (is_list options))
   (replace-guarded subject pattern replacement options)))

(defun replace-guarded
  ([subject (= (tuple 're_pattern _ _ _ _) regex) replacement options]
   (regex-replace regex subject replacement options))
  ([subject #"" #"" _] subject)
  ([subject () _ _] subject)
  ([subject #"" replacement options] (when (is_binary replacement))
   (if (get_value 'global options 'true)
     (intersperse subject (lambda () replacement) (list replacement))
     (concat replacement subject)))
  ([subject #"" replacement options]
   (if (get_value 'global options 'true)
     (intersperse subject
                  (lambda () (funcall replacement #""))
                  (list (funcall replacement #"")))
     (iolist_to_binary (list (funcall replacement #"") subject))))
  ([subject pattern replacement options]
   (case (get_value 'insert_replaced options 'undefined)
     (insert (when (=/= insert 'undefined) (=/= insert 'false))
      (warn (++ "ustring:replace/4 with the insert_replaced option is deprecated. "
                "Please use binary:replace/4 instead or pass an anonymous "
                "function as replacement"))
      (binary-replace subject
                      pattern
                      replacement
                      (cons (tuple 'insert_replaced insert)
                            (global-option options))))
     (_
      (iolist_to_binary
        (replace-matches subject
                         (find-matches subject pattern options)
                         replacement
                         0))))))

(defun global-option (options)
  (if (=/= (get_value 'global options 'true) 'false)
    '(global)
    '()))

(defun find-matches (subject pattern options)
  (if (get_value 'global options 'true)
    (binary-matches subject pattern)
    (case (binary-match subject pattern)
      ('nomatch '())
      (match (list match)))))

(defun intersperse (subject next-replacement acc)
  (case (next-gc subject)
    ((cons gc rest)
     (intersperse rest
                  next-replacement
                  (cons (funcall next-replacement) (cons gc acc))))
    (()
     (reverse-characters-to-binary acc))
    ((tuple 'error (binary byte (rest binary)))
     (iolist_to_binary
       (list (reverse-characters-to-binary acc)
             byte
             (intersperse rest
                          next-replacement
                          (list (funcall next-replacement))))))))

(defun replace-matches
  ([subject () _ n]
   (list (drop-prefix subject n)))
  ([subject (cons (tuple start width) matches) replacement n]
   (let ((prefix (binary_part subject n (- start n)))
         (middle (if (is_binary replacement)
                   replacement
                   (funcall replacement (binary_part subject start width)))))
     (cons prefix
           (cons middle
                 (replace-matches subject
                                  matches
                                  replacement
                                  (+ start width)))))))

(defspec (reverse 1)
  ([(t)] (t)))

(defun reverse
  ([string] (when (is_binary string))
   (reverse-graphemes (next-gc string) '())))

(defun reverse-graphemes
  ([(cons gc rest) acc]
   (reverse-graphemes (next-gc rest) (cons gc acc)))
  ([() acc]
   (characters_to_binary acc))
  ([(tuple 'error (binary byte (rest binary))) acc]
   (iolist_to_binary
     (list (characters_to_binary acc)
           byte
           (reverse-graphemes (next-gc rest) '())))))

(defspec (duplicate 2)
  ([(t) (non_neg_integer)] (t)))

(defun duplicate
  ([subject n] (when (is_binary subject) (is_integer n) (>= n 0))
   (binary-copy subject n)))

(defspec (codepoints 1)
  ([(t)] (list (codepoint))))

(defun codepoints
  ([string] (when (is_binary string))
   (codepoint-list string)))

(defun codepoint-list
  ([(binary (char utf8) (rest binary))]
   (cons (binary (char utf8)) (codepoint-list rest)))
  ([(binary byte (rest binary))]
   (cons (binary byte) (codepoint-list rest)))
  ([#""] '()))

(defspec (next-codepoint 1)
  ([(t)] (UNION (tuple (codepoint) (t)) 'undefined)))

(defun next-codepoint
  ([(binary (char utf8) (rest binary))]
   (tuple (binary (char utf8)) rest))
  ([(binary byte (rest binary))]
   (tuple (binary byte) rest))
  ([#""] 'undefined))

(defspec (valid? 1)
  ([(t)] (boolean)))

(defun valid? (string)
  (valid? string 'default))

(defspec (valid? 2)
  ([(t) (UNION 'default 'fast_ascii)] (boolean)))

(defun valid?
  ([string 'default] (when (is_binary string))
   (valid-utf8? string))
  ([string 'fast_ascii] (when (is_binary string))
   (valid-utf8-fast-ascii? string)))

(defun valid-utf8?
  ([(binary (_ utf8) (rest binary))] (valid-utf8? rest))
  ([#""] 'true)
  ([_] 'false))

(defun valid-utf8-fast-ascii?
  ([(binary (word (size 56)) (rest binary))]
   (when (=:= (band word #x80808080808080) 0))
   (valid-utf8-fast-ascii? rest))
  ([(binary (_ utf8) (rest binary))] (valid-utf8-fast-ascii? rest))
  ([#""] 'true)
  ([_] 'false))

(defspec (replace-invalid 1)
  ([(binary)] (t)))

(defun replace-invalid (bytes)
  (replace-invalid bytes (binary (#xFFFD utf8))))

(defspec (replace-invalid 2)
  ([(binary) (t)] (t)))

(defun replace-invalid
  ([bytes replacement] (when (is_binary bytes) (is_binary replacement))
   (replace-invalid-loop bytes replacement #"")))

(defun replace-invalid-loop
  ([(binary (char utf8) (rest binary)) replacement acc]
   (replace-invalid-loop rest
                         replacement
                         (binary (acc binary) (char utf8))))
  ([#"" _ acc] acc)
  ([bytes replacement acc]
   (replace-invalid-loop (drop-prefix bytes (invalid-sequence-size bytes))
                         replacement
                         (binary (acc binary) (replacement binary)))))

(defun invalid-sequence-size
  ([(binary (#b1110 (size 4)) (i (size 4)) (#b10 (size 2)) (ii (size 6))
            (_ binary))]
   (when (orelse (between? (bor (bsl i 6) ii) 32 863)
                 (between? (bor (bsl i 6) ii) 896 1023)))
   2)
  ([(binary (#b11110 (size 5)) (i (size 3)) (#b10 (size 2)) (ii (size 6))
            (#b10 (size 2)) (_ (size 6)) (_ binary))]
   (when (between? (bor (bsl i 6) ii) 16 271))
   3)
  ([(binary (#b11110 (size 5)) (i (size 3)) (#b10 (size 2)) (ii (size 6))
            (_ binary))]
   (when (between? (bor (bsl i 6) ii) 16 271))
   2)
  ([_] 1))

(defspec (chunk 2)
  ([(t) (UNION 'valid 'printable)] (list (t))))

(defun chunk
  ([#"" _] '())
  ([string trait]
   (when (is_binary string)
         (orelse (=:= trait 'valid) (=:= trait 'printable)))
   (let (((tuple char _) (next-codepoint string))
         (predicate (chunk-predicate trait)))
     (chunk-loop string '() #"" (funcall predicate char) predicate))))

(defun chunk-loop
  ([#"" acc #"" _ _] (reverse-list acc))
  ([#"" acc chunk _ _] (reverse-list (cons chunk acc)))
  ([string acc chunk flag predicate]
   (let (((tuple char rest) (next-codepoint string)))
     (if (=/= (funcall predicate char) flag)
       (chunk-loop rest (cons chunk acc) char (not flag) predicate)
       (chunk-loop rest
                   acc
                   (binary (chunk binary) (char binary))
                   flag
                   predicate)))))

(defun chunk-predicate
  (['valid] (lambda (char) (valid? char)))
  (['printable] (lambda (char) (printable? char))))

(defspec (graphemes 1)
  ([(t)] (list (grapheme))))

(defun graphemes
  ([string] (when (is_binary string))
   (grapheme-list string)))

(defun grapheme-list (string)
  (case (next-gc string)
    ((cons gc rest)
     (cons (to-binary gc) (grapheme-list rest)))
    (() '())
    ((tuple 'error (binary byte (rest binary)))
     (cons (binary byte) (grapheme-list rest)))))

(defspec (next-grapheme 1)
  ([(t)] (UNION (tuple (grapheme) (t)) 'undefined)))

(defun next-grapheme
  ([string] (when (is_binary string))
   (case (next-gc string)
     ((cons gc rest)
      (tuple (to-binary gc) (to-binary rest)))
     (() 'undefined)
     ((tuple 'error (binary byte (rest binary)))
      (tuple (binary byte) rest)))))

(defspec (next-grapheme-size 1)
  ([(t)] (UNION (tuple (pos_integer) (t)) 'undefined)))

(defun next-grapheme-size
  ([string] (when (is_binary string))
   (case (next-gc string)
     ((cons gc rest)
      (tuple (chardata-size gc) (to-binary rest)))
     (() 'undefined)
     ((tuple 'error (binary _ (rest binary)))
      (tuple 1 rest)))))

(defspec (first 1)
  ([(t)] (UNION (grapheme) 'undefined)))

(defun first
  ([string] (when (is_binary string))
   (case (next-gc string)
     ((cons gc _) (to-binary gc))
     (() 'undefined)
     ((tuple 'error (binary byte (_ binary))) (binary byte)))))

(defspec (last 1)
  ([(t)] (UNION (grapheme) 'undefined)))

(defun last
  ([#""] 'undefined)
  ([string] (when (is_binary string))
   (last-grapheme (next-gc string) #"")))

(defun last-grapheme
  ([(cons gc rest) _]
   (last-grapheme (next-gc rest) gc))
  ([() acc]
   (to-binary acc))
  ([(tuple 'error (binary byte (rest binary))) _]
   (last-grapheme (next-gc rest) (binary byte))))

(defspec (length 1)
  ([(t)] (non_neg_integer)))

(defun length
  ([string] (when (is_binary string))
   (grapheme-count string 0)))

(defun grapheme-count
  ([(= (binary byte1 byte2 (rest binary)) string) acc]
   (when (ascii-no-cr? byte1) (ascii-no-cr? byte2))
   (let ((skip (skip-length rest 1)))
     (grapheme-count (drop-prefix string skip) (+ acc skip))))
  ([string acc]
   (case (next-gc string)
     ((cons _ rest) (grapheme-count rest (+ acc 1)))
     (() acc)
     ((tuple 'error (binary _ (rest binary)))
      (grapheme-count rest (+ acc 1))))))

(defun skip-length
  ([(binary (word (size 56)) byte (rest binary)) acc]
   (when (ascii-no-cr? byte) (ascii-no-cr-swar? word))
   (skip-length rest (+ acc 8)))
  ([(binary byte (rest binary)) acc] (when (ascii-no-cr? byte))
   (skip-length rest (+ acc 1)))
  ([_ acc] acc))

(defspec (at 2)
  ([(t) (integer)] (UNION (grapheme) 'undefined)))

(defun at
  ([string position]
   (when (is_binary string) (is_integer position) (>= position 0))
   (grapheme-at string position))
  ([string position]
   (when (is_binary string) (is_integer position) (< position 0))
   (let ((from-start (+ (grapheme-count string 0) position)))
     (if (>= from-start 0)
       (grapheme-at string from-start)
       'undefined))))

(defun grapheme-at (string position)
  (first (drop-graphemes-prefix string position)))

(defun drop-graphemes-prefix (string count)
  (let ((remaining (byte-size-remaining-at string count)))
    (binary_part string (- (byte_size string) remaining) remaining)))

(defspec (slice 3)
  ([(t) (integer) (non_neg_integer)] (t)))

(defun slice
  ([_ _ 0] #"")
  ([string start width]
   (when (is_binary string) (is_integer start) (is_integer width)
         (>= start 0) (>= width 0))
   (slice-from string start width))
  ([string start width]
   (when (is_binary string) (is_integer start) (is_integer width)
         (< start 0) (>= width 0))
   (slice-from string (max (+ (grapheme-count string 0) start) 0) width)))

(defun slice-from (string start width)
  (let* ((rest (drop-graphemes-prefix string start))
         (from-end (byte-size-remaining-at rest width)))
    (drop-suffix rest from-end)))

(defspec (slice 2)
  ([(t) (slice-range)] (t)))

(defun slice
  ([string (tuple first last)]
   (when (is_binary string) (is_integer first) (is_integer last))
   (slice-range string first last 1))
  ([string (tuple first last step)]
   (when (is_binary string) (is_integer first) (is_integer last)
         (is_integer step) (> step 0))
   (slice-range string first last step))
  ([string (= (tuple first last step) range)]
   (when (is_binary string) (is_integer first) (is_integer last)
         (is_integer step))
   (error (tuple 'badarg
                 (tuple "ustring:slice/2 only accepts ranges with positive steps, got:"
                        range)))))

(defun slice-range
  ([#"" _ _ _] #"")
  ([_ first last _] (when (>= first 0) (>= last 0) (> first last)) #"")
  ([string first last step] (when (>= first 0))
   (let ((rest (drop-graphemes-prefix string first)))
     (cond ((=:= last -1)
            (slice-every rest (byte_size rest) step))
           ((andalso (>= last 0) (=:= step 1))
            (drop-suffix rest
                         (byte-size-remaining-at rest (+ (- last first) 1))))
           ((>= last 0)
            (slice-every rest (+ (- last first) 1) step))
           ('true
            (slice-every (slice-range-negative rest 0 last)
                         (byte_size string)
                         step)))))
  ([string first last step]
   (slice-every (slice-range-negative string first last)
                (byte_size string)
                step)))

(defun slice-range-negative (string first last)
  (let* (((tuple reversed-bytes total) (grapheme-sizes string '() 0))
         (start (max (add-if-negative first total) 0))
         (stop (add-if-negative last total)))
    (if (orelse (> start stop) (> start total))
      #""
      (let* ((end (min (+ stop 1) total))
             (kept-bytes (nth-tail (- total end) reversed-bytes))
             ((tuple length-bytes start-bytes)
              (split-bytes kept-bytes 0 (- end start))))
        (binary_part string start-bytes length-bytes)))))

(defun slice-every
  ([string _ 1] string)
  ([string count step] (slice-every string count step '())))

(defun slice-every
  ([string count step acc] (when (> count 0))
   (case (next-gc string)
     ((cons gc rest)
      (slice-every (drop-graphemes rest step) (- count step) step (cons gc acc)))
     (()
      (reverse-characters-to-binary acc))
     ((tuple 'error (binary byte (rest binary)))
      (iolist_to_binary
        (list (reverse-characters-to-binary acc)
              byte
              (slice-every (drop-graphemes rest step)
                           (- count step)
                           step
                           '()))))))
  ([_ _ _ acc]
   (reverse-characters-to-binary acc)))

(defun drop-graphemes
  ([string 1] string)
  ([string count]
   (case (next-gc string)
     ((cons _ rest) (drop-graphemes rest (- count 1)))
     (() #"")
     ((tuple 'error (binary _ (rest binary)))
      (drop-graphemes rest (- count 1))))))

(defun grapheme-sizes (string sizes total)
  (case (next-gc string)
    ((cons gc rest)
     (grapheme-sizes rest (cons (chardata-size gc) sizes) (+ total 1)))
    (()
     (tuple sizes total))
    ((tuple 'error (binary _ (rest binary)))
     (grapheme-sizes rest (cons 1 sizes) (+ total 1)))))

(defun add-if-negative
  ([value to-add] (when (< value 0)) (+ value to-add))
  ([value _] value))

(defun split-bytes
  ([rest acc 0] (tuple acc (sum rest)))
  ([() acc _] (tuple acc 0))
  ([(cons head tail) acc count]
   (split-bytes tail (+ head acc) (- count 1))))

(defspec (byte-slice 3)
  ([(t) (integer) (non_neg_integer)] (t)))

(defun byte-slice
  ([string start-bytes size-bytes]
   (when (is_binary string) (is_integer start-bytes) (is_integer size-bytes)
         (>= size-bytes 0))
   (let* ((total (byte_size string))
          (start (if (< start-bytes 0)
                   (max (+ total start-bytes) 0)
                   start-bytes)))
     (if (< start total)
       (drop-invalid-suffix (drop-invalid-prefix (drop-prefix string start))
                            size-bytes)
       #""))))

(defun drop-invalid-prefix
  ([(binary (#b10 (size 2)) (_ (size 6)) (rest binary))]
   (drop-invalid-prefix rest))
  ([rest] rest))

(defun drop-invalid-suffix (string size)
  (let ((last (- (min size (byte_size string)) 1)))
    (binary_part string 0 (valid-suffix-end string last 0))))

(defun valid-suffix-end
  ([string last truncated] (when (>= last 0))
   (let ((byte (byte-at string last)))
     (cond ((=< byte 127) (+ last 1))
           ((=< byte 191) (valid-suffix-end string (- last 1) (+ truncated 1)))
           ((=< byte 223) (codepoint-end last truncated 1))
           ((=< byte 239) (codepoint-end last truncated 2))
           ((=< byte 247) (codepoint-end last truncated 3))
           ('true (+ last 1)))))
  ([_ _ _] 0))

(defun codepoint-end (last truncated expected)
  (if (=:= truncated expected)
    (+ last truncated 1)
    last))

(defspec (starts-with? 2)
  ([(t) (UNION (t) (list (t)))] (boolean)))

(defun starts-with?
  ([string prefix] (when (is_binary string) (is_binary prefix))
   (starts-with-string? string prefix))
  ([string prefixes] (when (is_binary string) (is_list prefixes))
   (any? (lambda (prefix) (starts-with-string? string prefix)) prefixes))
  ([string pattern] (when (is_binary string))
   (warn "compiled patterns are deprecated in starts-with?")
   (case (binary-match string pattern)
     ((tuple 0 _) 'true)
     (_ 'false))))

(defun starts-with-string?
  ([string prefix] (when (is_binary prefix))
   (let ((prefix-size (byte_size prefix)))
     (if (=< prefix-size (byte_size string))
       (=:= prefix (binary_part string 0 prefix-size))
       'false))))

(defspec (ends-with? 2)
  ([(t) (UNION (t) (list (t)))] (boolean)))

(defun ends-with?
  ([string suffix] (when (is_binary string) (is_binary suffix))
   (ends-with-string? string suffix))
  ([string suffixes] (when (is_binary string) (is_list suffixes))
   (any? (lambda (suffix) (ends-with-string? string suffix)) suffixes)))

(defun ends-with-string?
  ([string suffix] (when (is_binary suffix))
   (let ((string-size (byte_size string))
         (suffix-size (byte_size suffix)))
     (if (=< suffix-size string-size)
       (=:= suffix (binary_part string (- string-size suffix-size) suffix-size))
       'false))))

(defspec (match? 2)
  ([(t) (regex)] (boolean)))

(defun match?
  ([string regex] (when (is_binary string))
   (=:= (regex-run regex string '(#(capture none))) 'match)))

(defspec (contains? 2)
  ([(t) (pattern)] (boolean)))

(defun contains?
  ([string contents] (when (is_binary string) (is_list contents))
   (list-contains? string (byte_size string) contents '()))
  ([string contents] (when (is_binary string))
   (orelse (=:= contents #"")
           (=/= (binary-match string contents) 'nomatch))))

(defun list-contains?
  ([string size (cons head tail) acc]
   (case (byte_size head)
     (0 'true)
     (head-size (when (> head-size size))
      (list-contains? string size tail acc))
     (_
      (list-contains? string size tail (cons head acc)))))
  ([_ _ () ()] 'false)
  ([string _ () contents]
   (=/= (binary-match string contents) 'nomatch)))

(defspec (to-charlist 1)
  ([(t)] (list (char))))

(defun to-charlist
  ([string] (when (is_binary string))
   (case (characters_to_list string)
     (result (when (is_list result)) result)
     ((tuple 'error encoded rest)
      (error (tuple 'unicode_conversion_error 'invalid encoded rest)))
     ((tuple 'incomplete encoded rest)
      (error (tuple 'unicode_conversion_error 'incomplete encoded rest))))))

(defspec (to-atom 1)
  ([(t)] (atom)))

(defun to-atom
  ([string] (when (is_binary string))
   (binary_to_atom string 'utf8)))

(defspec (to-existing-atom 1)
  ([(t)] (atom)))

(defun to-existing-atom
  ([string] (when (is_binary string))
   (binary_to_existing_atom string 'utf8)))

(defspec (to-integer 1)
  ([(t)] (integer)))

(defun to-integer
  ([string] (when (is_binary string))
   (binary_to_integer string)))

(defspec (to-integer 2)
  ([(t) (range 2 36)] (integer)))

(defun to-integer
  ([string base] (when (is_binary string) (is_integer base))
   (binary_to_integer string base)))

(defspec (to-float 1)
  ([(t)] (float)))

(defun to-float
  ([string] (when (is_binary string))
   (binary_to_float string)))

(defspec (bag-distance 2)
  ([(t) (t)] (float)))

(defun bag-distance
  ([_ #""] 0.0)
  ([#"" _] 0.0)
  ([string1 string2] (when (is_binary string1) (is_binary string2))
   (let* (((tuple bag1 length1) (string-to-bag string1 (map) 0))
          ((tuple bag2 length2) (string-to-bag string2 (map) 0))
          (diff1 (bag-difference bag1 bag2))
          (diff2 (bag-difference bag2 bag1)))
     (- 1 (/ (max diff1 diff2) (max length1 length2))))))

(defun string-to-bag (string bag total)
  (case (next-gc string)
    ((cons gc rest)
     (string-to-bag rest (bag-store bag gc) (+ total 1)))
    (()
     (tuple bag total))
    ((tuple 'error (binary byte (rest binary)))
     (string-to-bag rest (bag-store bag (binary byte)) (+ total 1)))))

(defun bag-store (bag gc)
  (map-update-with gc (lambda (current) (+ current 1)) 1 bag))

(defun bag-difference (bag1 bag2)
  (map-fold (lambda (gc count1 acc)
              (+ acc (max (- count1 (map-value gc bag2 0)) 0)))
            0
            bag1))

(defspec (jaro-distance 2)
  ([(t) (t)] (float)))

(defun jaro-distance
  ([string1 string2] (when (is_binary string1) (=:= string1 string2)) 1.0)
  ([_ #""] 0.0)
  ([#"" _] 0.0)
  ([string1 string2] (when (is_binary string1) (is_binary string2))
   (jaro_similarity string1 string2)))

(defspec (myers-difference 2)
  ([(t) (t)] (list (tuple (UNION 'eq 'ins 'del) (t)))))

(defun myers-difference
  ([string1 string2] (when (is_binary string1) (is_binary string2))
   (map-list (match-lambda
               ([(tuple kind chars)] (tuple kind (iolist_to_binary chars))))
             (list-myers-difference (graphemes string1) (graphemes string2)))))

(defun list-myers-difference (list1 list2)
  (find-script 0 (list (tuple 0 list1 list2 '()))))

(defun find-script (envelope paths)
  (case (each-diagonal (- 0 envelope) envelope paths '())
    ((tuple 'done edits) (compact-reverse edits '()))
    ((tuple 'next next-paths) (find-script (+ envelope 1) next-paths))))

(defun compact-reverse
  ([() acc] acc)
  ([(cons (tuple kind elem) rest) (cons (tuple last-kind result) acc)]
   (when (=:= kind last-kind))
   (compact-reverse rest (cons (tuple kind (cons elem result)) acc)))
  ([rest
    (cons (tuple 'eq elem)
          (cons (tuple 'ins inserted)
                (cons (tuple 'eq other) acc)))]
   (when (=:= elem inserted))
   (compact-reverse rest
                    (cons (tuple 'ins elem)
                          (cons (tuple 'eq (++ elem other)) acc))))
  ([(cons (tuple kind elem) rest) acc]
   (compact-reverse rest (cons (tuple kind (list elem)) acc))))

(defun each-diagonal
  ([diag limit _ next-paths] (when (> diag limit))
   (tuple 'next (reverse-list next-paths)))
  ([diag limit paths next-paths]
   (let (((tuple path rest) (proceed-path diag limit paths)))
     (case (follow-snake path)
       ((tuple 'cont next-path)
        (each-diagonal (+ diag 2) limit rest (cons next-path next-paths)))
       ((tuple 'done edits)
        (tuple 'done edits))))))

(defun proceed-path
  ([0 0 (list path)] (tuple path '()))
  ([diag limit (= (cons path _) paths)] (when (=:= diag (- 0 limit)))
   (tuple (move-down path) paths))
  ([diag limit (list path)] (when (=:= diag limit))
   (tuple (move-right path) '()))
  ([_ _ (cons path1 (cons path2 rest))]
   (if (> (element 1 path1) (element 1 path2))
     (tuple (move-right path1) (cons path2 rest))
     (tuple (move-down path2) (cons path2 rest)))))

(defun move-right
  ([(tuple y list1 (cons elem rest) edits)]
   (tuple y list1 rest (cons (tuple 'ins elem) edits)))
  ([(tuple y list1 () edits)]
   (tuple y list1 '() edits)))

(defun move-down
  ([(tuple y (cons elem rest) list2 edits)]
   (tuple (+ y 1) rest list2 (cons (tuple 'del elem) edits)))
  ([(tuple y () list2 edits)]
   (tuple (+ y 1) '() list2 edits)))

(defun follow-snake
  ([(tuple y (cons elem1 rest1) (cons elem2 rest2) edits)]
   (when (=:= elem1 elem2))
   (follow-snake (tuple (+ y 1) rest1 rest2 (cons (tuple 'eq elem1) edits))))
  ([(tuple _ () () edits)]
   (tuple 'done edits))
  ([path]
   (tuple 'cont path)))

(defun regex-run (regex string options)
  (case (re:run string regex (cons 'report_errors options))
    ((tuple 'error reason)
     (error (tuple 'system_limit reason)))
    (result result)))

(defun regex-split
  ([_ #"" options]
   (if (get_value 'trim options 'false) '() '(#"")))
  ([regex string options]
   (let ((on (get_value 'on options 'first)))
     (case (regex-run regex string (list 'global (tuple 'capture on)))
       ((tuple 'match matches)
        (regex-split-loop matches
                          string
                          0
                          (parts-to-index (get_value 'parts options 'infinity))
                          (get_value 'trim options 'false)
                          (get_value 'include_captures options 'false)))
       ('match (list string))
       ('nomatch (list string))))))

(defun regex-split-loop
  ([_ string offset _ 'true _] (when (=< (byte_size string) offset))
   '())
  ([_ string offset 1 _ _]
   (list (drop-prefix string offset)))
  ([() string offset _ _ _]
   (list (drop-prefix string offset)))
  ([(cons (cons (tuple pos _) more) rest) string offset counter trim captures]
   (when (< pos offset))
   (regex-split-loop (cons more rest) string offset counter trim captures))
  ([(cons () rest) string offset counter trim captures]
   (regex-split-loop rest string offset counter trim captures))
  ([(cons (cons (tuple pos width) more) rest) string offset counter trim 'true]
   (let ((new-offset (+ pos width))
         (keep (- pos offset))
         (part (binary_part string offset (- pos offset)))
         (match (binary_part string pos width))
         (matches (cons more rest)))
     (cond ((andalso (=:= keep 0) (=/= offset 0) (=:= width 0))
            (regex-split-loop matches string new-offset (- counter 1) trim 'true))
           ((andalso (=:= keep 0) (=:= trim 'true))
            (cons match
                  (regex-split-loop matches
                                    string
                                    new-offset
                                    (- counter 1)
                                    trim
                                    'true)))
           ('true
            (cons part
                  (cons match
                        (regex-split-loop matches
                                          string
                                          new-offset
                                          (- counter 1)
                                          trim
                                          'true)))))))
  ([(cons (cons (tuple pos width) more) rest) string offset counter trim 'false]
   (let ((new-offset (+ pos width))
         (keep (- pos offset))
         (matches (cons more rest)))
     (if (andalso (=:= keep 0)
                  (orelse (=:= trim 'true)
                          (andalso (=/= offset 0) (=:= width 0))))
       (regex-split-loop matches string new-offset counter trim 'false)
       (cons (binary_part string offset keep)
             (regex-split-loop matches
                               string
                               new-offset
                               (- counter 1)
                               trim
                               'false))))))

(defun regex-replace (regex string replacement options)
  (let ((run-options (cons '#(capture all index) (global-option options)))
        (template (if (is_binary replacement)
                    (parse-replacement replacement)
                    replacement)))
    (case (regex-run regex string run-options)
      ('nomatch string)
      ((tuple 'match (= (cons first _) matches)) (when (is_list first))
       (iolist_to_binary (regex-replace-loop string 0 template matches)))
      ((tuple 'match match)
       (iolist_to_binary (regex-replace-loop string 0 template (list match)))))))

(defun regex-replace-loop
  ([string offset _ ()]
   (list (drop-prefix string offset)))
  ([string offset replacement (cons groups rest)]
   (let (((cons (tuple pos width) _) groups))
     (cons (binary_part string offset (- pos offset))
           (cons (expand-replacement string replacement groups)
                 (regex-replace-loop string (+ pos width) replacement rest))))))

(defun expand-replacement
  ([string replacement (cons group _)] (when (is_function replacement 1))
   (funcall replacement (regex-group string group)))
  ([string template groups]
   (lc ((<- part template))
     (cond ((is_binary part) part)
           ((>= part (erlang:length groups)) #"")
           ('true (regex-group string (nth (+ part 1) groups)))))))

(defun regex-group
  ([_ (tuple pos _)] (when (< pos 0)) #"")
  ([string (tuple pos width)] (binary_part string pos width)))

(defun parse-replacement
  ([#""] '())
  ([(binary 92 #\g 123 (rest binary))] (when (> (byte_size rest) 0))
   (let (((tuple digits (binary 125 (tail binary))) (pick-integer rest)))
     (cons (list_to_integer digits) (parse-replacement tail))))
  ([(binary 92 92 (rest binary))]
   (cons (binary 92) (parse-replacement rest)))
  ([(binary 92 digit (rest binary))] (when (between? digit #\0 #\9))
   (let (((tuple digits tail) (pick-integer rest)))
     (cons (list_to_integer (cons digit digits)) (parse-replacement tail))))
  ([(binary byte (rest binary))]
   (case (parse-replacement rest)
     ((cons head tail) (when (is_binary head))
      (cons (binary byte (head binary)) tail))
     (parts
      (cons (binary byte) parts)))))

(defun pick-integer
  ([(binary digit (rest binary))] (when (between? digit #\0 #\9))
   (let (((tuple digits tail) (pick-integer rest)))
     (tuple (cons digit digits) tail)))
  ([rest] (tuple '() rest)))

(defun byte-size-remaining-at
  ([string 0] (chardata-size string))
  ([(= (binary byte1 byte2 (rest binary)) string) n]
   (when (> n 0) (ascii-no-cr? byte1) (ascii-no-cr? byte2))
   (let ((skip (min (skip-length rest 1) n)))
     (byte-size-remaining-at (drop-prefix string skip) (- n skip))))
  ([string n] (when (> n 0))
   (case (next-gc string)
     ((cons _ rest) (byte-size-remaining-at rest (- n 1)))
     (() 0)
     ((tuple 'error (binary _ (rest binary)))
      (byte-size-remaining-at rest (- n 1))))))

(defun chardata-size
  ([data] (when (is_binary data)) (byte_size data))
  ([()] 0)
  ([(cons head tail)] (+ (chardata-size head) (chardata-size tail)))
  ([char] (when (=< char #x007F)) 1)
  ([char] (when (=< char #x07FF)) 2)
  ([char] (when (=< char #xFFFF)) 3)
  ([_] 4))

(defun to-binary
  ([data] (when (is_binary data)) data)
  ([char] (when (is_integer char)) (binary (char utf8)))
  ([()] #"")
  ([(cons head tail)] (concat (to-binary head) (to-binary tail))))

(defun reverse-characters-to-binary (acc)
  (characters_to_binary (reverse-list acc)))

(defun warn (message)
  (io:format 'standard_error "warning: ~s~n" (list message)))
