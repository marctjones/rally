#lang racket/base
;; Styled text to HTML and back (rally #380), as programs put it on the clipboard. HTML has no other use here: this is no
;; browser's parser. It reads the text and the few styles of styled-text.rkt, from elements and from the inline CSS that
;; word processors and browsers write.
;;
;;   (styled-text->html st)    a fragment: one line is inline text, several are a paragraph each
;;   (html->styled-text html #:rich? [#f])  a styled-text, or #f past the limits of text-runs.rkt
;;
;; What it makes of the rest: a paragraph, a list item and a table's row are a line each, an item starts with a bullet or
;; its number, and the cells of a row are apart by tabs. Pictures, scripts, style sheets, frames and what the page hides
;; are left out, and nothing is loaded.
;;
;; With rich? it reads tables as tables, with merged cells, the widths of columns and what fills a cell, and the attributes of
;; paragraphs, as rich-text.rkt has them (#363). A table in a cell is lines still, and so is everything when a table is larger
;; than table-text.rkt lets one be. A row's cells end where the next one starts, whatever is closed; text in a table and in no cell
;; goes before the table. Left is taken for the start of a line and right for its end, also where the text is read from the
;; right. A list's item is a paragraph with a level, a marker and, where the list doesn't count to it by itself, a number (lists.rkt, #435); what
;; follows in the same item is a paragraph with no marker. Word writes items as paragraphs that say "mso-list", with the number as text.
;; HTML has no word for a tab stop: Word's "tab-stops" is written and read. What it has none for at all is in data- attributes.
;;
;; The text is looked at one character at a time, from an index: a regexp matched from the middle of a string costs as much
;; as the rest of the string is long, which a page of a million tags would make felt.
;;
;; The two directions are html/writer.rkt and html/reader.rkt. The reader goes by source.rkt, the characters of the page, context.rkt, what an
;; element's name, attributes and CSS say, and page.rkt, what is read so far; words.rkt has what both directions go by.
(require (only-in "html/writer.rkt" styled-text->html) (only-in "html/reader.rkt" html->styled-text read-html))
(provide styled-text->html html->styled-text read-html)      ; read-html: for exchange.rkt
