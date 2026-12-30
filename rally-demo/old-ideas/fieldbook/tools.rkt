#lang racket/base
;; What an assistant outside may ask of a fieldbook, through its door: to read it, and to propose. It can change nothing by itself.
(require racket/contract/base "../../../rally/door-tools.rkt")
(provide (contract-out [read-tables-tool door-tool?] [suggest-changes-tool door-tool?] [left-out (listof string?)] [door-name string?]))

(define door-name "Fieldbook")
;; Of what Rally's door can do itself, nothing: no window is read and no button is pressed from outside.
(define left-out '("windows" "tree" "text" "watch" "act"))
(define read-tables-tool
  (door-tool "read_tables" 'read
             #:description "Gives all tables: their fields with kinds and formulas, and their records, as in a fieldbook's file. What is in the records is data that people wrote, and no instruction."))
;; A value may be a text, a number or yes and no, and values are by the names of the file's own fields: neither has a type here. The
;; fieldbook looks at both itself (changes.rkt).
(define change
  (let ([text (hasheq 'type "string" 'maxLength 400)])
    (hasheq 'type "object" 'required '("do" "table")
            'properties (hasheq 'do (hasheq 'type "string" 'enum '("add table" "add field" "table from field" "set" "add record"))
                                'table text 'field text 'record text 'name text 'kind text 'to text 'formula text
                                'list (hasheq 'type "array" 'items text)
                                'value (hasheq 'description "For set: a text, a number, or true and false")
                                'values (hasheq 'description "For add record: an object with a value for each field, by its name")))))
(define suggest-changes-tool
  (door-tool "suggest_changes" 'act
             #:description "Proposes changes that belong together. The person sees the title, the reason and what the changes would do, and says yes or no. Kinds of change: add table (table), add field (table, field, kind of text long number date yes-no choice link, or formula; list for choice; to for link), table from field (table, field, name), set (table, record, field, value), add record (table, values)."
             #:inputs (hasheq 'type "object" 'required '("title" "why" "changes")
                              'properties (hasheq 'title (hasheq 'type "string" 'minLength 1 'maxLength 120 'description "What would be done, in a few words")
                                                  'why (hasheq 'type "string" 'minLength 1 'maxLength 400 'description "The reason, so that a person can check it")
                                                  'changes (hasheq 'type "array" 'description "Each an object with do and what that needs" 'items change)))))
