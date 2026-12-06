# ais

A Haskell decoder for AIS (ITU-R M.1371-6) messages from NMEA `!AIVDM` sentences.

## Usage

The repository is a `cabal.project` of five packages, each with `lib/` and `test/`
mirroring its own module tree:

| Package          | Modules                      | Is                                              |
| ---------------- | ---------------------------- | ----------------------------------------------- |
| `braille-canvas` | `Braille.Canvas`             | dot-addressed drawing in Unicode braille        |
| `geo`            | `Geo.*`                      | positions, distance, projection, coastlines     |
| `ais`            | `AIS`, `AIS.Message.*`, ...  | the decoder, sources and vessel tracking        |
| `ais-tui`        | `AIS.TUI.*`                  | the table and the map in the terminal           |
| `ais-cli`        | `AIS.CLI.*`                  | options, and the `ais` executable               |

Build with `nix develop` then `cabal build`, and run the tests with `cabal test`.

You can also receive with an RTL-SDR using `rtl_ais`,
which is included in the dev shell.

In one terminal:

```bash
rtl_ais -n
```

In another:

```bash
cabal run exe:ais -- --udp 10110
```

To see the vessels in range as a table instead of a stream of messages:

```bash
cabal run exe:ais -- --udp 10110 --tui
```

Press `q` to quit.

To also have the distance and bearing of each vessel from your antenna, and a map,
say where the antenna is and give a GeoJSON file of coastlines.
[Natural Earth](https://www.naturalearthdata.com/)'s 10 m coastline works:

```bash
curl -LO https://raw.githubusercontent.com/nvkelso/natural-earth-vector/master/geojson/ne_10m_coastline.geojson
cabal run exe:ais -- --udp 10110 --tui --here 33.607,-117.93 --coast ne_10m_coastline.geojson
```

Both are optional. The map also works without a coastline, and without `--here`
it is centred on the vessels that were heard.

| Key | What it does |
| --- | --- |
| `m` | Switch between the table and the map |
| `+` / `-` | Zoom in and out |
| arrow keys | Pan the map |
| `c` | Fit the map to the vessels again |
| `q` or Ctrl-C | Quit |

For more detail than 10 m gives, such as the channels of a harbour, use a
coastline extract from OpenStreetMap or GSHHG as the file.
