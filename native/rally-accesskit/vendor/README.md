`accesskit_atspi_common` is AccessKit's crate of that name, version 0.21.2 (MIT or Apache 2.0, github.com/AccessKit/accesskit; the licences are
in `../licenses`), with these changes, each marked "Rally:". In `src/node.rs` a node that can be opened has AT-SPI's states expandable, and expanded or
collapsed. Without it Orca does not say whether a branch of a tree or a choice is open (rally #13).
In `src/adapter.rs` a list that has just been added sends no "selection changed": when a dialog closed, Orca read what was chosen in every list
behind it. `src/node.rs` also has a heading's and a tree row's level, which landmark one is and what is current among AT-SPI's attributes, says that a link was
followed, and lists a program's own actions after the click, by their descriptions. `src/text_attributes.rs` says which word is spelt wrong.
Take them out when AccessKit does these itself.
