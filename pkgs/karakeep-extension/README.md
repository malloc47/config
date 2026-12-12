# karakeep-extension

Karakeep's browser extension built from the same source as nixpkgs'
`karakeep` (so it matches the server's API), plus the patches here:

- `0001`: unwrap link-wrapping proxies (Menlo Security) when saving, in the
  "already saved" badge and in "View in Karakeep"; setting "Unwrap links
  from".
- `0002`: "Save multiple tabs" page (selected tabs or the whole window, with
  lists, tags and an option to close them) and tab groups saved as lists
  under "Tab groups" and restored as groups; setting "Saving a group again"
  (mirror, add, snapshot). Reached from the save page or "Save multiple
  tabs…" on the toolbar icon's right-click menu.
- `0003`: create a list from that page's list picker ("Search or create a
  list…"), like tags.
- `0004`: pick tabs from several windows on that page (a window dropdown;
  ticks are kept per tab across windows, saved together, closed in their own
  windows), and "Open in a tab" to pop the page out into a full, wider tab
  that follows tabs opening and closing.
- `0005`: a search box on that page filtering tabs by title or URL (every
  word must match), in the chosen window or, with "All windows" (remembered),
  every window under headings; All/None act on the matches.
- `0006`: shift-click range selection in that tab list (over the tabs shown,
  setting the range to the clicked tab's new state).
- `0007`: "Close tabs after saving" closes a window whole when all its tabs
  were saved (blank new-tab pages aside), so Chrome can restore it from
  history; a popped-out page in it moves to a window that stays (or its own).

Installed by `home/modules/karakeep-extension.nix` to
`~/.local/share/karakeep-extension`: load it once in `chrome://extensions`
(Developer mode → Load unpacked) and click its reload button after updates.
Settings live in Chrome's synced storage, so set the server and API key once
per browser profile.

## Updating the patches

They're a git series on top of the nixpkgs source. When `karakeep` changes
version in nixpkgs, or to change the extension:

```sh
git clone https://github.com/karakeep-app/karakeep && cd karakeep
git checkout cli/v<version>           # nixpkgs' tag, see karakeep's package.nix
for p in <nixpkgs>/pkgs/by-name/ka/karakeep/patches/{use-local-font,dont-lock-pnpm-version}.patch; do
  patch -p1 < "$p"; done
git commit -qam nixpkgs && git tag base
git am <config>/pkgs/karakeep-extension/patches/*.patch   # resolve conflicts
# ...edit, commit...
git format-patch -N --zero-commit --no-signature -o <config>/pkgs/karakeep-extension/patches base..
```

The build runs `tsc`, so type errors fail it.
