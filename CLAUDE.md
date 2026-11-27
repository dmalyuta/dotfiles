# Notes for Claude

## bin/edit_image: saved settings must stay compatible

Each commit of an image (GUI or `--batch`) saves the settings, erase boxes and
crop box it was made with in `.edit_image_originals/<name>.json`, next to the
image. The GUI starts from that file when the image is opened again. These
files are kept long term, so any change to the script must keep them working
in both directions:

- **Backward compatible:** a newer script must load every file an older one
  wrote, using defaults for anything missing.
- **Forward compatible:** an older script must load a file a newer one wrote,
  ignoring what it does not know, and must not drop those unknown fields when
  it commits again.

Concretely, when changing the script:

- Never rename a setting or saved field, or change what its value means. Add
  a new name instead.
- A new setting that changes the output needs a `saved_default` in `SETTINGS`:
  the value that reproduces the old output, used for files written before the
  setting existed. Its normal `default` can differ.
- A new field that supersedes an old one (like `crop_quad` over `crop`) is
  written together with the old field's best approximation, and records that
  approximation, so a later change by an older version (which only updates
  the old field) can be detected and the stale new field ignored.
- Reading a saved file must never fail: ignore unknown or invalid entries and
  clamp out-of-range values.
- Writing keeps unknown fields and settings of the existing file.
- GUI-only state (for example the min-area histogram window) goes under `gui`.
- Bump `SAVED_FORMAT` only if no compatible change is possible. Older versions
  then refuse to commit over such files.
- Keep the "Saved settings" comment block in the script in sync with these
  rules, and test a round trip against an old file (e.g. one without the new
  field) after any change.
