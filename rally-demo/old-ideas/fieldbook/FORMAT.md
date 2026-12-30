# The file of a fieldbook

A fieldbook is one JSON file in UTF-8. Any program that reads JSON can read it, and any program or person may change it.

```json
{
"format": "fieldbook 2",
"tables": [
  {"name": "Customers",
   "fields": [
    {"name": "Name", "kind": "text"},
    {"name": "Owes", "kind": "formula", "formula": "sum of Owed of Repairs"}
   ],
   "records": [
    {"id": "a5cfb74387-43", "Name": "Dana Whitlock", "Owes": "310.40"}
   ]}
],
"inside": {"format": "rally-demo-things 1", "things": [], "steps": []}
}
```

## What is in it

- **`format`** is `"fieldbook 2"`. Another value is refused.
- **`tables`** has everything as it is now, by the names that a person sees.
  - A field has a `name` and a `kind`: `text`, `long` (longer text), `number`, `date`, `yes-no`, `choice` (with its `list`), `link` (with `to`, the
    name of a table), `formula` (with its `formula`) or `rule` (a yes or no by rules, with its `rule`, a line for each way in which it is so).
  - A record has an `id`, which stays the same for as long as the record is there, and a value for each field, by the field's name. Numbers and yes or no are
    JSON's own, dates are `"2027-03-18"`, a link is the name of the record that it leads to, and `null` is empty. The first field of a table is what
    its records are called.
  - Two fields of one name are told apart as `Name` and `Name (2)`.
- **`inside`** is what Fieldbook works from: every thing with its own identity, the forms' layout too, and each step that stands, with who, when, and the
  values before and after. A step that was taken back is not in it.
- **`what-ifs`**, in `inside`, is only there when something is being tried out. Each has a `name`, `by` whom, and in `things` what it has otherwise than the file: a
  thing under its identity, or `null` for one that it lacks. `from` says the same of the file as it was when the what-if last took over its changes.
- **`changed-by`** is optional: the name of the program that changed the file.

**The steps keep what was deleted.** Whoever gets the file can read it there. The scripts that were made of what somebody did have the names and values
that were used then. File, Save a Copy Without History writes the tables and forms without the steps, the what-ifs and the scripts.

## Changing it from outside

Change `tables`, leave `inside` as it is, and put a name into `changed-by`. When Fieldbook opens the file, it finds what is different and makes
one step of it, with that name as its author. It is in the list of what was done, and can be taken back like any other step.

- A record without an `id` is new. A record that is left out is deleted.
- A name that no field has yet makes a new field. Its kind is guessed from the values, unless `fields` says it.
- A name in a link that no record has yet makes a new record in the table that it leads to.
- A new entry in `tables` is a new table, and a changed `formula` or `rule` is taken over.

**Not taken from outside**: the result of a formula or a rule, since it is worked out again; a table or field that is left out, which stays; and another `kind`
for a field that is there. A value that doesn't fit its field, such as a word in a number, refuses the whole file with a message that names it.

A file without `inside` is read as a new file. So a program can write a fieldbook from nothing with `format` and `tables`.
