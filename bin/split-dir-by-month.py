#!/usr/bin/env python3
"""Move the files of each DIRECTORY (default: .) into subdirectories named
after their month, such as 2026-03/, when it holds more than MIN_FILES
files (default: 1000) from more than MIN_MONTHS months (default: 1).

Only regular files directly in a directory are moved; subdirectories
and symlinks stay where they are. A file is never overwritten: if its
month directory already has one with the same name, it stays put.
Safe to stop and rerun. Don't run it on files a program expects to
stay where they are.
"""

import argparse
import datetime
import os
import re
import shutil
import subprocess
import sys

# Dates in file names that -d name recognizes: the timezone of the time
# in the name (None for local time), and a regex with the named groups
# year, month, day, hour, minute and second. Add an entry to recognize
# another naming scheme; the first one that matches wins.
NAME_DATE_PATTERNS = [
    # Pixel camera: PXL_20240302_230536230.jpg, PXL_..._2.MP.jpg
    (datetime.timezone.utc,
     r"^PXL_(?P<year>\d{4})(?P<month>\d{2})(?P<day>\d{2})"
     r"_(?P<hour>\d{2})(?P<minute>\d{2})(?P<second>\d{2})"),
    # Android camera apps: IMG_20240302_230536.jpg, VID_20240302_230536.mp4,
    # IMG_20240302_230536_123.jpg
    (None,
     r"^(?:IMG|VID)_(?P<year>\d{4})(?P<month>\d{2})(?P<day>\d{2})"
     r"_(?P<hour>\d{2})(?P<minute>\d{2})(?P<second>\d{2})"),
]

DATE_FIELDS = ("year", "month", "day", "hour", "minute", "second")


def warn(message):
    print(message, file=sys.stderr)


def list_files(directory):
    """The regular files directly in directory, as DirEntry objects."""
    try:
        with os.scandir(directory) as entries:
            return [entry for entry in entries
                    if entry.is_file(follow_symlinks=False)]
    except OSError as error:
        sys.exit(f"couldn't list the files in {directory}: {error}")


def date_from_name(file_name):
    """The date in file_name as an aware datetime, None if no pattern
    matches. Raises ValueError for an impossible date, such as month 13."""
    for timezone, regex in NAME_DATE_PATTERNS:
        match = re.match(regex, file_name)
        if not match:
            continue
        date_parts = [int(match.group(field)) for field in DATE_FIELDS]
        try:
            name_date = datetime.datetime(*date_parts, tzinfo=timezone)
        except ValueError as error:
            date_text = "{:04}-{:02}-{:02} {:02}:{:02}:{:02}".format(*date_parts)
            raise ValueError(f"'{date_text}' isn't a valid date ({error})") from error
        # A naive (local) datetime becomes aware in local time here.
        return name_date.astimezone()
    return None


def modification_month(entry):
    modified = datetime.datetime.fromtimestamp(entry.stat(follow_symlinks=False).st_mtime)
    return modified.strftime("%Y-%m")


def guess_months(files, use_names=False):
    """Which month directory each of files (DirEntry objects, from one
    directory) goes to.

    Returns a mapping from file name to month (YYYY-MM): the month of
    the file's modification date or, with use_names (-d name), of the
    date in its name where it holds one (see NAME_DATE_PATTERNS), in
    local time: for a UTC time near midnight on the 1st, that can be
    the previous month. With use_names, also prints how many files got
    their month from their name and how many didn't.
    """
    if not use_names:
        return {entry.name: modification_month(entry) for entry in files}
    file_months = {}
    named_count = unmatched_count = rejected_count = 0
    # The modification date is only read for files whose name gives no
    # month, which saves a stat per file on a slow network mount.
    for entry in files:
        try:
            name_date = date_from_name(entry.name)
        except ValueError as error:
            warn(f"not using the date in {entry.path}: {error}")
            rejected_count += 1
            file_months[entry.name] = modification_month(entry)
            continue
        if name_date is None:
            unmatched_count += 1
            file_months[entry.name] = modification_month(entry)
            continue
        file_months[entry.name] = name_date.strftime("%Y-%m")
        named_count += 1
    print(f"took the month of {named_count} files from their names;"
          f" {unmatched_count} names matched no pattern and {rejected_count} had an"
          " invalid date, so those keep their modification month")
    return file_months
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


def maybe_split_by_month(directory, min_files=1000, min_months=1, date_source=None):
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
    file_months = guess_months(files, use_names=date_source == "name")

    months = sorted(set(file_months.values()))
    file_count = len(file_months)
    if len(months) <= min_months:
        # With the default of 1, this keeps a rerun with -r from nesting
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


def fatal(error):
    sys.exit(f"couldn't list the directories under {error.filename}: {error.strerror}")


def split_crowded_directories(top_directory, recursive, min_files, min_months,
                              date_source):
    """Splits top_directory if it has more than min_files files, or with
    recursive, each directory under it (itself included) that does."""
    if not os.path.isdir(top_directory):
        sys.exit(f"not a directory: {top_directory}")
    if not recursive:
        had_enough_files = maybe_split_by_month(top_directory, min_files, min_months,
                                                date_source)
        if not had_enough_files:
            warn(f"not splitting {top_directory}: too few files directly in it"
                 " (see -n; -r checks subdirectories)")
        return
    # Bottom-up, a directory comes after the subdirectories os.walk
    # read from it, so the month directories a split creates aren't
    # visited. os.walk skips unreadable directories unless told not to.
    found_crowded = False
    for directory, _, _ in os.walk(top_directory, topdown=False, onerror=fatal):
        # Directories below the limit are skipped without a message:
        # they're most of them, and listing each would bury the splits.
        had_enough_files = maybe_split_by_month(directory, min_files, min_months,
                                                date_source)
        if had_enough_files:
            found_crowded = True
    if not found_crowded:
        warn(f"not splitting anything under {top_directory}:"
             " no directory has enough files (see -n)")


def main():
    parser = argparse.ArgumentParser(
        description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("-r", "--recursive", action="store_true",
                        help="also split every directory below each DIRECTORY")
    parser.add_argument("-n", dest="min_files", type=int, default=1000,
                        help="split only directories with more than this many files")
    parser.add_argument("-m", dest="min_months", type=int, default=1,
                        help="split only directories whose files span more than"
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

    for top_directory in args.directories:
        split_crowded_directories(top_directory, args.recursive, args.min_files,
                                  args.min_months, args.date_source)

if __name__ == "__main__":
    main()
