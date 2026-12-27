# urdfeus model gallery (web)

Interactive browser gallery of the **718 EusLisp models** converted to URDF by
`eus2urdf`, from two model sets:

- **jskeus** (657) — robots/objects/scenes + darwin + irteus/demo sample robots
- **kxreus** (61) — the [kxreus](https://github.com/inabajsk/kxreus) robots
  (`*kxr-all-robot-names*` + `*khr-robot-names*`), which are built procedurally
  in EusLisp rather than stored as `.l` model files

Search and filter the grid by type *and* by source, click a model to view it in
3D, and drag the joint sliders to articulate it (open drawers/doors, pose arms,
…).

- `index.html` — single-page gallery + viewer (three.js + [urdf-loader], CDN, no build step)
  - grid with search / type filter / source filter (the source chip row only
    appears when the manifest holds more than one collection); click a model
    for a full-screen 3D viewer
  - joint sliders (articulate doors/drawers/arms), **Frames** (eus `:handle`
    grasp poses + `:attention` points; shown by default, markers always on,
    names appear on hover), a **Move** gizmo (click an object →
    translate/rotate it; e.g. rearrange furniture in a scene), and **hover an
    object to see its name** (per-object in scenes, via `objects.json`)
  - deep links: `?m=<name>` opens a model, add `&frames=1` to show grasp frames
- `manifest.json` — model list (name, kind, collection, link/joint counts, urdf path)
- `thumbnails/` — one preview WebP per model (lossless, ~2.5x smaller than PNG)
- `models/` — the converted ROS packages: `<name>/urdf/*.urdf`,
  `<name>/meshes/*.glb`, and `<name>/frames.json` (grasp/attention frames).
  `<name>/collection.txt` names the model set a package came from; packages
  without one are jskeus'
- `walk/` — legged robots of the gallery walking in the browser (see below)

## Walking robots

`walk/` simulates 14 four-legged and 70 two-legged robots of the gallery with
MuJoCo WASM (CDN, no build step). Drive them with sliders, keys (W/S, A/D, Q/E)
or, on phones, thumb pads. Deep link: `walk/?m=<name>`.

- `walk/data/robots.json` — robots, their policy and test results
- `walk/data/<name>.json` — physics model (MJCF) and constants of one robot
- `walk/data/policy_*.bin` — network weights, little-endian float16, mostly
  shared between robots
- `walk/c/` — C99 code to run a policy outside the browser; *Download for C*
  packs it with the weights and constants of the robot on screen

The policies come from reinforcement learning in simulation, on a flat floor
only, and were never tried on a real robot. The training code is not in this
repository, so `make_gallery_site.py` does not regenerate `walk/data`.

## Run locally

```bash
cd docs
python3 -m http.server 8000
# open http://localhost:8000/  (deep link: ?m=h7-robot)
```

Everything the viewer needs lives under `docs/` (`index.html`, `manifest.json`,
`thumbnails/`, and the model packages under `models/`), so no symlink or extra
setup is required.

## Deploy to GitHub Pages

Pages builds from `.github/workflows/pages.yml` (repo *Settings → Pages →
Source → GitHub Actions*). The workflow copies `docs/` to the site root and
adds the browser converter, built from `web/`, alongside it:

| URL | built from |
| --- | ---------- |
| `https://iory.github.io/urdfeus/` | `docs/` — this gallery |
| `https://iory.github.io/urdfeus/walk/` | `docs/walk/` — walking robots |
| `https://iory.github.io/urdfeus/convert/` | `web/` — URDF to EusLisp in the browser |

The gallery itself stays a committed, build-free static site (Draco-compressed
`.glb` keeps `models/` to ~40 MB), so no git-lfs or external hosting is needed.

Regenerate everything (after changing the converter or model set):

```bash
python3 tools/export_models.py        # (re)writes docs/models/<name>/ (Draco glb)

# kxreus' robots, which need a kxreus checkout and irteusgl to instantiate
python3 tools/export_kxr_models.py --kxreus ~/src/github.com/inabajsk/kxreus \
    --out docs/models --layout packages --draco --set all

python3 tools/make_gallery_site.py    # rebuilds docs/thumbnails/ + manifest.json
```

`make_gallery_site.py` reuses thumbnails that already exist, so adding a few
models only renders those few; pass `--force` to re-render everything (e.g.
after changing the renderer). Draco compression needs `DracoPy`, which the
`draco` extra pulls in: `uv run --extra draco python tools/...`.

[urdf-loader]: https://github.com/gkjohnson/urdf-loaders
