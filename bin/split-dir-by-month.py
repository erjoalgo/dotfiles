#!/usr/bin/env python3
"""Move the files of each DIRECTORY (default: .) into subdirectories named
after their month, such as 2026-03/, when it holds more than MIN_FILES
files (default: 1000) from at least MIN_MONTHS months (default: 2).

Only regular files directly in a directory are moved; subdirectories
and symlinks stay where they are. A file is never overwritten: if its
month directory already has one with the same name, it stays put.
Safe to stop and rerun. Don't run it on files a program expects to
stay where they are.
"""

import argparse
import dataclasses
import datetime
import os
import re
import shutil
import subprocess
import sys

@dataclasses.dataclass(frozen=True)
class NameDatePattern:
    """A naming scheme whose names hold the date a file was made."""
    # Matches the name from its start, with the named groups year, month,
    # day, hour, minute and second.
    regex: str
    # The timezone of the time in the name; None for local time.
    timezone: datetime.tzinfo | None = None


# Dates in file names that -d name recognizes. Add an entry to recognize
# another naming scheme; the first one that matches wins.
NAME_DATE_PATTERNS = [
    # Pixel camera: PXL_20240302_230536230.jpg, PXL_..._2.MP.jpg
    NameDatePattern(
        regex=r"^PXL_(?P<year>\d{4})(?P<month>\d{2})(?P<day>\d{2})"
              r"_(?P<hour>\d{2})(?P<minute>\d{2})(?P<second>\d{2})",
        timezone=datetime.timezone.utc),
    # Android camera apps: IMG_20240302_230536.jpg, VID_20240302_230536.mp4,
    # IMG_20240302_230536_123.jpg
    NameDatePattern(
        regex=r"^(?:IMG|VID)_(?P<year>\d{4})(?P<month>\d{2})(?P<day>\d{2})"
              r"_(?P<hour>\d{2})(?P<minute>\d{2})(?P<second>\d{2})"),
]

DATE_FIELDS = ("year", "month", "day", "hour", "minute", "second")


def warn(message):
    print(message, file=sys.stderr)


def list_files(directory):
    """The regular files directly in directory, as DirEntry objects."""
    with os.scandir(directory) as entries:
        return [entry for entry in entries
                if entry.is_file(follow_symlinks=False)]


def date_from_name(file_name):
    """The date in file_name as an aware datetime, None if no pattern
    matches. Raises ValueError for an impossible date, such as month 13."""
    for pattern in NAME_DATE_PATTERNS:
        match = re.match(pattern.regex, file_name)
        if not match:
            continue
        date_parts = [int(match.group(field)) for field in DATE_FIELDS]
        name_date = datetime.datetime(*date_parts, tzinfo=pattern.timezone)
        # A naive (local) datetime becomes aware in local time here.
        return name_date.astimezone()
    return None


def modification_month(entry):
    modified = datetime.datetime.fromtimestamp(entry.stat(follow_symlinks=False).st_mtime)
    return modified.strftime("%Y-%m")


def guess_month(entry, use_names=False):
    """Which month directory the file entry (a DirEntry) goes to, and
    where that month came from: "name" or "modification date".

    The month (YYYY-MM) is that of the file's modification date or, with
    use_names (-d name), of the date in its name where it holds one (see
    NAME_DATE_PATTERNS), in local time: for a UTC time near midnight on
    the 1st, that can be the previous month. The modification date is
    only read when the name gives no month, which saves a stat per file
    on a slow network mount.
    """
    if use_names:
        try:
            name_date = date_from_name(entry.name)
        except ValueError as error:
            warn(f"not using the date in {entry.path}: {error}")
            name_date = None
        if name_date is not None:
            return name_date.strftime("%Y-%m"), "name"
    return modification_month(entry), "modification date"
    named_count = unmatched_count = rejected_count = 0
    for file_name in file_months:
        try:
            name_date = date_from_name(file_name)
        except ValueError as error:
            warn(f"not using the date in {directory}/{file_name}: {error}")
            rejected_count += 1
            continue
        if name_date is None:
            unmatched_count += 1
            continue
        file_months[file_name] = name_date.strftime("%Y-%m")
        named_count += 1
    print(f"took the month of {named_count} files in {directory} from their names;"
          f" {unmatched_count} names matched no pattern and {rejected_count} had an"
          " invalid date, so those keep their modification month")
    return file_months


def fix_dates_from_exif(directory):
    print(f"dating files in {directory} from their metadata:", flush=True)
    # DateTimeOriginal is when a photo was taken, so it wins over
    # CreateDate, which videos have instead. Video times are in UTC.
    # Files with neither fail the -if and keep their date; exiftool's
    # summary counts them. exiftool only recurses with -r.
    exiftool = subprocess.run(
        ["exiftool", "-m", "-api", "QuickTimeUTC",
         "-if", "$DateTimeOriginal or $CreateDate",
         "-FileModifyDate<CreateDate", "-FileModifyDate<DateTimeOriginal",
         directory])
    # exiftool exits 2 when every file failed the -if: no file has a date.
    if exiftool.returncode == 2:
        warn(f"no file in {directory} has a date in its metadata; dates unchanged")
    elif exiftool.returncode != 0:
        sys.exit(f"exiftool failed to date the files in {directory}")


def maybe_split_by_month(directory, min_files=1000, min_months=2, date_source=None):
    """Splits directory if it has more than min_files files directly in
    it. Returns whether it had that many: a directory with fewer is
    left alone without a message, for the caller to report or not."""
    files = list_files(directory)
    if len(files) <= min_files:
        return False
    if date_source == "exif":
        # Each file's modification date is read only after this, since
        # DirEntry.stat isn't cached until it's first called.
        fix_dates_from_exif(directory)
    use_names = date_source == "name"
    file_months = {}
    named_count = 0
    for entry in files:
        month, month_source = guess_month(entry, use_names)
        file_months[entry.name] = month
        if month_source == "name":
            named_count += 1
    if use_names:
        print(f"took the month of {named_count} files from their names; the other"
              f" {len(files) - named_count} keep their modification month")

    months = sorted(set(file_months.values()))
    file_count = len(file_months)
    if len(months) < min_months:
        # With the default of 2, this keeps a rerun with -r from nesting
        # a month directory inside another of the same name.
        warn(f"not splitting {directory}: its {file_count} files span only"
             f" {len(months)} month(s): {' '.join(months)}")
        return True

    print(f"splitting {directory}: {file_count} files from {len(months)} months")
    moved_counts = {}
    for file_name, month in file_months.items():
        month_directory = os.path.join(directory, month)
        destination = os.path.join(month_directory, file_name)
        if os.path.lexists(destination):
            warn(f"not moving {directory}/{file_name}: {destination} exists")
            continue
        os.makedirs(month_directory, exist_ok=True)
        os.rename(os.path.join(directory, file_name), destination)
        moved_counts[month] = moved_counts.get(month, 0) + 1

    if not moved_counts:
        warn(f"nothing moved in {directory}")
        return True
    print(f"moved into month directories of {directory}/:")
    for month in sorted(moved_counts):
        print(f"  {month}: {moved_counts[month]} files")
    return True


def split_crowded_directories(top_directory, recursive, min_files, min_months,
                              date_source):
    """Splits top_directory if it has more than min_files files, or with
    recursive, each directory under it (itself included) that does.

    A directory that can't be read or split, such as one without
    permission, is reported and skipped, and the rest go on. Returns how
    many directories were skipped that way."""
    if not os.path.isdir(top_directory):
        sys.exit(f"not a directory: {top_directory}")
    if not recursive:
        try:
            had_enough_files = maybe_split_by_month(top_directory, min_files,
                                                    min_months, date_source)
        except OSError as error:
            warn(f"skipping {top_directory}: {error}")
            return 1
        if not had_enough_files:
            warn(f"not splitting {top_directory}: too few files directly in it"
                 " (see -n; -r checks subdirectories)")
        return 0

    def fatal(error):
        sys.exit(f"couldn't list the directories under {error.filename}: {error.strerror}")

    # Bottom-up, a directory comes after the subdirectories os.walk
    # read from it, so the month directories a split creates aren't
    # visited. os.walk skips unreadable directories unless told not to.
    found_crowded = False
    skipped_count = 0
    for directory, _, _ in os.walk(top_directory, topdown=False, onerror=fatal):
        # Directories below the limit are skipped without a message:
        # they're most of them, and listing each would bury the splits.
        try:
            had_enough_files = maybe_split_by_month(directory, min_files, min_months,
                                                    date_source)
        except OSError as error:
            warn(f"skipping {directory}: {error}")
            skipped_count += 1
            continue
        if had_enough_files:
            found_crowded = True
    if not found_crowded and skipped_count == 0:
        warn(f"not splitting anything under {top_directory}:"
             " no directory has enough files (see -n)")
    return skipped_count


def main():
    parser = argparse.ArgumentParser(
        description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("-r", "--recursive", action="store_true",
                        help="also split every directory below each DIRECTORY")
    parser.add_argument("-n", dest="min_files", type=int, default=1000,
                        help="split only directories with more than this many files")
    parser.add_argument("-m", dest="min_months", type=int, default=2,
                        help="split only directories whose files span at least"
                             " this many months")
    parser.add_argument("-d", dest="date_source", choices=["name", "exif"],
                        help="where a file's month comes from, instead of its"
                             " modification date. name: the date in its name, for"
                             " names matching one of NAME_DATE_PATTERNS (in the"
                             " script); files are only moved. exif: its EXIF or"
                             " video metadata, which first becomes its modification"
                             " date (needs exiftool, from libimage-exiftool-perl)."
                             " Files without one keep their modification month.")
    parser.add_argument("directories", metavar="DIRECTORY", nargs="*", default=["."])
    args = parser.parse_args()
    # Progress lines stay in order with the warnings on stderr when piped.
    sys.stdout.reconfigure(line_buffering=True)

    if args.date_source == "exif" and not shutil.which("exiftool"):
        sys.exit("-d exif needs exiftool: apt-get install libimage-exiftool-perl")

    skipped_count = 0
    for top_directory in args.directories:
        skipped_count += split_crowded_directories(
            top_directory, args.recursive, args.min_files, args.min_months,
            args.date_source)
    # The skipped directories were each reported; the exit status says
    # the run didn't do everything it was asked to.
    if skipped_count:
        sys.exit(f"skipped {skipped_count} directories after errors; see above")

if __name__ == "__main__":
    main()
