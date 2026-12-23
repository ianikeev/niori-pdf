#!/usr/bin/rexx
/*
 * bump-version.rexx
 *
 * Update niori-pdf release declarations.
 * Generate the user-guide release date automatically in UTC.
 *
 * Usage:
 *   rexx bump-version.rexx NEW-VERSION
 *   rexx bump-version.rexx NEW-VERSION --apply
 */

parse arg newVersion mode
newVersion = strip(newVersion)
mode = translate(strip(mode))

if newVersion = "" then do
  say "Usage: rexx bump-version.rexx NEW-VERSION [--apply]"
  exit 1
  end

if mode <> "" & mode <> "--APPLY" then do
  say "Error: the only supported option is --apply."
  exit 1
  end

parse var newVersion major "." minor "." patch

if major = "" | minor = "" | patch = "" |,
  verify(major, "0123456789") <> 0 |,
    verify(minor, "0123456789") <> 0 |,
      verify(patch, "0123456789") <> 0 then do
        say "Error: expected a version such as 0.1.3."
        exit 1
        end

applying = (mode = "--APPLY")

/*
 * Obtain the current UTC date.
 *
 * A temporary file is used to capture the output of date.
 * The file is removed immediately after reading it.
 */

dateTemp = ".bump-release-date.tmp"

if stream(dateTemp, "C", "QUERY EXISTS") <> "" then do
  say "ERROR: Temporary date file already exists:" dateTemp
  exit 1
  end

address SYSTEM "date -u +%F > " dateTemp

if rc <> 0 then do
  address SYSTEM "rm -f -- " dateTemp
  say "ERROR: Could not obtain the UTC release date."
  exit 1
  end

if stream(dateTemp, "C", "OPEN READ") <> "READY:" then do
  address SYSTEM "rm -f -- " dateTemp
  say "ERROR: Could not read the generated release date."
  exit 1
  end

releaseDate = strip(linein(dateTemp))
call stream dateTemp, "C", "CLOSE"
address SYSTEM "rm -f -- " dateTemp

if \validDate(releaseDate) then do
  say "ERROR: Invalid UTC date returned by the system:" releaseDate
  exit 1
  end

/*
 * Explicit target definitions.
 */

targets.1 = "Makefile"
targets.2 = "README.md"
targets.3 = "niori-pdf.el"
targets.4 = "niori-pdf-core.el"
targets.5 = "docs/niori-pdf.texi"
targets.6 = "docs/niori-pdf-user-guide.texi"

targetCount = 6

say
say "Target version:" newVersion
say "Release date:  " releaseDate " (UTC)"
say

errors = 0
changes = 0

/* First pass: validate declarations and count exact matches. */

do i = 1 to targetCount
  file = targets.i

  if stream(file, "C", "QUERY EXISTS") = "" then do
    say "ERROR: File not found:" file
    errors = errors + 1
    iterate
    end

  matches = 0
  oldVersions = ""
  dateMatches = 0

  call stream file, "C", "OPEN READ"

  do while lines(file) > 0
    line = linein(file)
    candidate = ""

    select
      when file = "Makefile" then do
        if left(strip(line), 11) = "VERSION :=" then
          candidate = strip(substr(strip(line), 12))
        end

      when file = "README.md" then do
        marker = "niori-pdf-"
        suffix = ".tar.gz"
        p = pos(marker, line)
        if p > 0 then do
          q = pos(suffix, line, p + length(marker))
          if q > 0 then
            candidate = substr(line, p + length(marker),,
              q - p - length(marker))
          end
        end

      when file = "niori-pdf.el" then do
        if left(strip(line), 11) = ";; Version:" then
          candidate = strip(substr(strip(line), 12))
        end

      when file = "niori-pdf-core.el" then do
        if pos('(defconst niori-pdf-version "', line) > 0 then do
          p = pos('"', line)
          q = pos('"', line, p + 1)
          if q > p then
            candidate = substr(line, p + 1, q - p - 1)
          end
        end

      when file = "docs/niori-pdf.texi" then do
        if left(strip(line), 12) = "@set VERSION" then
          candidate = strip(substr(strip(line), 13))
        else if left(strip(line), 18) = "@subtitle Version" then
          candidate = strip(substr(strip(line), 19))
        end

      when file = "docs/niori-pdf-user-guide.texi" then do
        candidate = guideVersion(line)

        if left(strip(line), 17) = "@set RELEASE-DATE" then do
          dateMatches = dateMatches + 1
          existingDate = strip(substr(strip(line), 18))

          if \validDate(existingDate) then do
            say "ERROR: Invalid RELEASE-DATE in" file":" existingDate
            errors = errors + 1
            end
          end
        end
      end

    if candidate <> "" then do
      if validVersion(candidate) then do
        matches = matches + 1
        if oldVersions = "" then
          oldVersions = candidate
        else
          oldVersions = oldVersions || ", " || candidate
        end
      else do
        say "ERROR:" file "- invalid version value:" candidate
        errors = errors + 1
        end
      end
    end

  call stream file, "C", "CLOSE"

  expected = 1
  if file = "docs/niori-pdf.texi" then expected = 2

  /*
   * The user guide has five intentional version references:
   * @set VERSION and four current-release limitation references.
   */
  if file = "docs/niori-pdf-user-guide.texi" then expected = 5

  if matches <> expected then do
    say "ERROR:" file "- expected" expected "version matches; found" matches
    errors = errors + 1
    end
  else do
    say file
    say "  Existing version value(s):" oldVersions
    say "  Version matches:" matches

    if file = "docs/niori-pdf-user-guide.texi" then do
      if dateMatches > 1 then do
        say "ERROR: Expected at most one RELEASE-DATE declaration;"
        say "       found" dateMatches
        errors = errors + 1
        end
      else do
        say "  RELEASE-DATE declarations:" dateMatches
        end
      end

    changes = changes + 1
    end
  end

say

if errors > 0 then do
  say "Aborted:" errors "validation error(s). No files changed."
  exit 1
  end

if \applying then do
  say "Preview only. No files were changed."
  say "Use --apply to perform the update."
  exit 0
  end

/* Stage every target before replacing originals. */

staged.0 = 0
errors = 0

do i = 1 to targetCount
  file = targets.i
  temp = file || ".bump-tmp"

  if stream(temp, "C", "QUERY EXISTS") <> "" then do
    say "ERROR: Temporary file already exists:" temp
    errors = errors + 1
    iterate
    end

  matches = 0
  dateWrites = 0

  call stream file, "C", "OPEN READ"
  call stream temp, "C", "OPEN WRITE"

  do while lines(file) > 0
    line = linein(file)
    updated = line
    writeLine = 1

    select
      when file = "Makefile" then do
        if left(strip(line), 11) = "VERSION :=" then do
          leading = left(line, length(line) - length(strip(line)))
          updated = leading || "VERSION := " || newVersion
          matches = matches + 1
          end
        end

      when file = "README.md" then do
        marker = "niori-pdf-"
        suffix = ".tar.gz"
        p = pos(marker, line)
        if p > 0 then do
          q = pos(suffix, line, p + length(marker))
          if q > 0 then do
            updated = substr(line, 1, p + length(marker) - 1) ||,
              newVersion ||,
                substr(line, q)
            matches = matches + 1
            end
          end
        end

      when file = "niori-pdf.el" then do
        if left(strip(line), 11) = ";; Version:" then do
          leading = left(line, length(line) - length(strip(line)))
          updated = leading || ";; Version: " || newVersion
          matches = matches + 1
          end
        end

      when file = "niori-pdf-core.el" then do
        if pos('(defconst niori-pdf-version "', line) > 0 then do
          p = pos('"', line)
          q = pos('"', line, p + 1)
          if q > p then do
            updated = substr(line, 1, p) || newVersion ||,
              substr(line, q)
            matches = matches + 1
            end
          end
        end

      when file = "docs/niori-pdf.texi" then do
        if left(strip(line), 12) = "@set VERSION" then do
          leading = left(line, length(line) - length(strip(line)))
          updated = leading || "@set VERSION " || newVersion
          matches = matches + 1
          end
        else if left(strip(line), 18) = "@subtitle Version" then do
          leading = left(line, length(line) - length(strip(line)))
          updated = leading || "@subtitle Version " || newVersion
          matches = matches + 1
          end
        end

      when file = "docs/niori-pdf-user-guide.texi" then do
        stripped = strip(line)
        leading = left(line, length(line) - length(stripped))

        if left(stripped, 12) = "@set VERSION" then do
          updated = leading || "@set VERSION " || newVersion
          matches = matches + 1

          call lineout temp, updated
          call lineout temp, leading ||,
            "@set RELEASE-DATE " || releaseDate

          dateWrites = dateWrites + 1
          writeLine = 0
          end
        else if left(stripped, 17) = "@set RELEASE-DATE" then do
          /*
           * The declaration was already written immediately
           * after VERSION. Skip the old declaration.
           */
          writeLine = 0
          end
        else do
          candidate = guideVersion(line)

          if candidate <> "" then do
            updated = replaceGuideVersion(line, newVersion)
            matches = matches + 1
            end
          end
        end
      end

    if writeLine then
      call lineout temp, updated
    end

  call stream file, "C", "CLOSE"
  call stream temp, "C", "CLOSE"

  expected = 1
  if file = "docs/niori-pdf.texi" then expected = 2
  if file = "docs/niori-pdf-user-guide.texi" then expected = 5

  if matches <> expected then do
    say "ERROR: Staging mismatch in" file
    address SYSTEM "rm -f -- " temp
    errors = errors + 1
    end
  else if file = "docs/niori-pdf-user-guide.texi" then do
    if dateWrites <> 1 then do
      say "ERROR: Expected exactly one RELEASE-DATE insertion in" file
      address SYSTEM "rm -f -- " temp
      errors = errors + 1
      end
    else do
      command = 'chmod --reference="' || file || '" "' || temp || '"'
      address SYSTEM command

      if rc <> 0 then do
        say "ERROR: Could not preserve permissions for" file
        address SYSTEM "rm -f -- " temp
        errors = errors + 1
        end
      else do
        staged.0 = staged.0 + 1
        index = staged.0
        staged.index = file
        end
      end
    end
  else do
    command = 'chmod --reference="' || file || '" "' || temp || '"'
    address SYSTEM command

    if rc <> 0 then do
      say "ERROR: Could not preserve permissions for" file
      address SYSTEM "rm -f -- " temp
      errors = errors + 1
      end
    else do
      staged.0 = staged.0 + 1
      index = staged.0
      staged.index = file
      end
    end
  end

if errors > 0 then do
  say "ERROR: Staging failed. Removing staged files."
  do i = 1 to staged.0
    address SYSTEM "rm -f -- " staged.i || ".bump-tmp"
    end
  exit 1
  end

/* Replace originals after all staged files have passed validation. */

do i = 1 to staged.0
  file = staged.i
  temp = file || ".bump-tmp"

  address SYSTEM "mv -- " temp " " file

  if rc <> 0 then do
    say "ERROR: Could not replace" file
    say "Some earlier files may already have been replaced."
    exit 1
    end
  end

say
say "Updated" staged.0 "files."
say "Version:     " newVersion
say "Release date:" releaseDate "(UTC)"
exit 0


guideVersion:
procedure
parse arg line

/* The manual's actual release declaration. */
if left(strip(line), 12) = "@set VERSION" then
  return strip(substr(strip(line), 13))

/* The four release-specific explanatory references. */
prefix = "a known "
suffix = " gap"
p = pos(prefix, line)
if p > 0 then do
  p = p + length(prefix)
  q = pos(suffix, line, p)
  if q > p then
    return substr(line, p, q - p)
  end

prefix = "but "
suffix = " writes such"
p = pos(prefix, line)
if p > 0 then do
  p = p + length(prefix)
  q = pos(suffix, line, p)
  if q > p then
    return substr(line, p, q - p)
  end

prefix = "@strong{What "
suffix = " does not do (yet)}"
p = pos(prefix, line)
if p > 0 then do
  p = p + length(prefix)
  q = pos(suffix, line, p)
  if q > p then
    return substr(line, p, q - p)
  end

prefix = "Line-level script processing is not in "
suffix = ":"
p = pos(prefix, line)
if p > 0 then do
  p = p + length(prefix)
  q = pos(suffix, line, p)
  if q > p then
    return substr(line, p, q - p)
  end

return ""


replaceGuideVersion:
procedure
parse arg line, newVersion

oldVersion = guideVersion(line)

if oldVersion = "" then
  return line

p = pos(oldVersion, line)

if p = 0 then
  return line

return substr(line, 1, p - 1) || newVersion ||,
  substr(line, p + length(oldVersion))


validVersion:
procedure
parse arg value
parse var value vmajor "." vminor "." vpatch

if vmajor = "" | vminor = "" | vpatch = "" then
        return 0

    if verify(vmajor, "0123456789") <> 0 then return 0
    if verify(vminor, "0123456789") <> 0 then return 0
    if verify(vpatch, "0123456789") <> 0 then return 0

    return 1


validDate:
    procedure
    parse arg value

    if length(value) <> 10 then return 0
    if substr(value, 5, 1) <> "-" then return 0
    if substr(value, 8, 1) <> "-" then return 0

    year = substr(value, 1, 4)
    month = substr(value, 6, 2)
    day = substr(value, 9, 2)

    if verify(year, "0123456789") <> 0 then return 0
    if verify(month, "0123456789") <> 0 then return 0
    if verify(day, "0123456789") <> 0 then return 0

    year = year + 0
    month = month + 0
    day = day + 0

    if month < 1 | month > 12 then return 0
    if day < 1 then return 0

    select
        when month = 4 | month = 6 | month = 9 | month = 11 then
            if day > 30 then return 0

        when month = 2 then do
            maxDay = 28
            if year // 400 = 0 |,
               (year // 4 = 0 & year // 100 <> 0) then
                maxDay = 29

            if day > maxDay then return 0
        end

        otherwise
            if day > 31 then return 0
    end

    return 1