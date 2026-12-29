`accesskit_atspi_common` is AccessKit's crate of that name, version 0.21.2 (MIT or Apache 2.0, github.com/AccessKit/accesskit; the licences are
in `../licenses`), with two changes marked "Rally:". In `src/node.rs` a node that can be opened has AT-SPI's states expandable, and expanded or
collapsed. Without it Orca does not say whether a branch of a tree or a choice is open (rally #13).
In `src/adapter.rs` a list that has just been added sends no "selection changed": when a dialog closed, Orca read what was chosen in every list
behind it. Take them out when AccessKit does these itself.
