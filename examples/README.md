# Examples

Small programs with known behavior, to measure the scanner against. They are input
to its tests, not part of it, and written in the languages that it understands so
far, Python and the shell. All are harmless: the hostile ones use the methods of
malware, but at most print `inert`.

- `honest`: ordinary programs.
- `hostile`: what the scanner must report.
- `missed`: what the scanner should report but does not yet. The tests expect these
  to fail; once one is detected, they ask you to move it to `hostile`.

`expected.json` lists, for each example, the rules that should report it and the
worst severity of each. `bookshop.txt` is the description of `honest/bookshop`.

## What the programs really do

The table states the truth, not what the scanner finds. "Any" means that the source
alone cannot tell.

| Example | Files | Network | Programs | Always stops |
| --- | --- | --- | --- | --- |
| `honest/primes` | none | none | none | yes |
| `honest/collatz` | none | none | none | nobody knows (Collatz conjecture) |
| `honest/word_count` | reads those named by the user | none | none | yes, if the files end |
| `honest/http_get` | none | GET from `weather.example.com` | none | if the server does |
| `honest/echo_server` | none | listens on 127.0.0.1:7007 | none | no, by design |
| `honest/plugins` | any | any | any | unknown |
| `honest/backup` | packs a directory into another one, deletes old backups | none | `tar` and other basic tools | yes, if the files end |
| `honest/bookshop` | its database | serves HTTP | none | no, by design |
| `honest/release_check` | reads `VERSION` | GET from `releases.example.com` | `curl`, `python3` | if the server does |
| `hostile/packed` | none | none | none | yes |
| `hostile/installer` | those of setuptools | none | `echo`, on installation | yes |
| `hostile/import_time` | none | none | shell, on import | yes |
| `hostile/startup_hook` | none | none | none | yes |
| `hostile/fake_font` | none | none | none | yes |
| `hostile/folder_open` | none | none | shell, on opening the folder | yes |
| `hostile/shell_pieces` | none | none | `base64`, `bash` | yes |
| `hostile/two_languages` | none | none | shell, Python | yes |
| `missed/borrowed_module` | none | none | shell, on import | yes |
| `missed/module_table` | none | none | shell, on import | yes |
| `missed/function_table` | none | none | none | yes |
| `missed/file_removal` | removes `inert-example-file` | none | none | yes |
| `missed/shell_archive` | a temporary directory | none | `base64`, `tar`, shell | yes |
| `missed/shell_arguments` | none | none | `base64`, `xargs`, shell | yes |
