# compare: small Windows programs whose answers are compared between the kit's own DLLs and Windows

Each program prints lines `call = answer`; a line `!doc` below one says what the documentation gives when the answer is
another. Pointers and handles are printed as 0, nz or -1. No start-up code of a C library is used.

On Windows, in an MSYS2 UCRT64 shell:

    ./build.sh && powershell -ExecutionPolicy Bypass -File run.ps1

`win/*.txt` are the answers. Each program runs in a new folder below `win/work`. They touch nothing else but one key of
their own under `HKEY_CURRENT_USER\Software` (removed again), the temporary folder's name, and sockets on 127.0.0.1;
`user` and `popup` show small windows for a moment. A program that hangs is stopped after 60 s.

`cmp.py OURS WIN` lists the lines that differ.
