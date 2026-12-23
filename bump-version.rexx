#!/usr/bin/rexx

/*
 * bump-version.rexx
 *
 * Update the niori-pdf release version in exactly three files.
 *
 * Usage:
 *   rexx bump-version.rexx
 *   rexx bump-version.rexx --apply
 */

oldVersion = "0.1.1"
newVersion = "0.1.2"

parse upper arg mode .

if mode <> "" & mode <> "--APPLY" then do
    say "Usage: rexx bump-version.rexx [--apply]"
    exit 1
end

applying = (mode = "--APPLY")

targets.1 = "Makefile"
targets.2 = "README.md"
targets.3 = "niori-pdf.el"

say
if applying then
    say "Updating release version:" oldVersion "->" newVersion
else
    say "Preview: release version" oldVersion "->" newVersion
say

total = 0
errors = 0

do i = 1 to 3
    file = targets.i
    matches = 0

    if stream(file, "C", "QUERY EXISTS") = "" then do
        say "ERROR: File not found:" file
        errors = errors + 1
        iterate
    end

    input = file
    output = file || ".version-tmp"

    call stream input, "C", "OPEN READ"
    call stream output, "C", "OPEN WRITE"

    do while lines(input) > 0
        line = linein(input)
        updated = line

        select
            when file = "Makefile" &,
                 pos("VERSION := " || oldVersion, line) > 0 then do
                updated = changestr(oldVersion, line, newVersion)
                matches = matches + 1
            end

            when file = "README.md" &,
                 pos("niori-pdf-" || oldVersion || ".tar.gz", line) > 0 then do
                updated = changestr(oldVersion, line, newVersion)
                matches = matches + 1
            end

            when file = "niori-pdf.el" &,
                 pos(";; Version: " || oldVersion, line) > 0 then do
                updated = changestr(oldVersion, line, newVersion)
                matches = matches + 1
            end

            otherwise nop
        end

        call lineout output, updated
    end

    call stream input, "C", "CLOSE"
    call stream output, "C", "CLOSE"

    if matches <> 1 then do
        say "ERROR:" file "expected exactly one match; found" matches
        errors = errors + 1
        address SYSTEM "rm -f -- " output
    end
    else do
        total = total + 1
        say file "- one version declaration found"

        if applying then do
            address SYSTEM "mv -- " output " " file
            if rc <> 0 then do
                say "ERROR: Could not replace" file
                errors = errors + 1
            end
        end
        else
            address SYSTEM "rm -f -- " output
    end
end

say

if errors > 0 then do
    say "Aborted with" errors "error(s)."
    exit 1
end

if total <> 3 then do
    say "ERROR: Expected three files."
    exit 1
end

if applying then
    say "Updated all three release version declarations."
else do
    say "All three declarations are ready."
    say "Run with --apply to perform the replacement."
end

exit 0
