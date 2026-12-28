#lang racket/base
;; Styled text to RTF and back (rally #380), as word processors and TextEdit put it on the clipboard.
;;
;;   (styled-text->rtf st)   a document, all of it ASCII
;;   (rtf->styled-text rtf #:rich? [#f])  a styled-text, or #f for what is no RTF, is past the limits of text-runs.rkt, or has
;;                           text in an East Asian code page with no Unicode beside it: the plain text says that better
;;
;; RTF is groups in braces, control words that hold to the end of their group, and characters. A group may be a
;; "destination", such as a font table or a picture, whose characters are not the document's text. Only the font table is
;; read, for which fonts have characters of one width, a field's instruction, for where a link goes, and the colour table, for
;; what fills a cell. Pictures and embedded objects are passed over.
;;
;; With rich? it reads tables and the attributes of paragraphs, as rich-text.rkt has them (#363). RTF has no table, only rows, each
;; with the right edge of its cells: rows with no text between them are a table, and an edge that any of them has is one of its columns.
;; A table in a cell is lines, and so is everything when a table is larger than table-text.rkt lets one be.
;;
;; RTF counts the items of lists itself (#435): a table of lists says how each level of one is numbered, and a paragraph which list and
;; which level it is in. Where rich text starts a number anew, or an item looks different from those before it, a new list begins here.
;; An item's further paragraphs, which have no marker, are written as indented text, for RTF has no word for them.
;;
;; The two directions are rtf/writer.rkt and rtf/reader.rkt. The reader goes by tokens.rkt; group.rkt, what holds in a group; lists.rkt and tables.rkt,
;; what RTF says of those; and body.rkt, what is read so far. units.rkt has the measures of both directions.
(require (only-in "rtf/writer.rkt" styled-text->rtf) (only-in "rtf/reader.rkt" rtf->styled-text read-rtf))
(provide styled-text->rtf rtf->styled-text read-rtf)      ; read-rtf: for exchange.rkt
