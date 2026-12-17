# IWER, for vault's tests only

`iwer.min.js` is the npm package `iwer` 2.8.0's `build/iwer.min.js`,
unchanged (MIT, `LICENSE` here): Meta's Immersive Web Emulation Runtime,
a WebXR device written in JavaScript. `vault/tests/xr.sh` loads it into
a test browser ahead of vault's page, so that the page's headset code
runs with an emulated headset, controller and hand. No browser on the
development machine has a real one. It is used by that test and nothing
else: vault's page does not load it.

    https://registry.npmjs.org/iwer/-/iwer-2.8.0.tgz
    integrity sha512-7TKWVKl/FCPP7WMCqkwCod1peol4EkSmgveOdbtpjuACBSqVumFXjy/UUnMWMUjaaLNWwZZGXDkI+J6il+r5FQ==
    (npm's; the tarball fetched was checked against it)
    sha256 of iwer.min.js: 79fb12295642d3cbab36b28a2a4ba8b4a48a5053ce70057da2f249b67daa9780
