# three.js, as Heist's 3D viewer uses it

Files from the npm package `three` 0.187.0 (MIT, `LICENSE` here), copied
unchanged, so that the viewer works with no network and its versions do
not move:

    https://registry.npmjs.org/three/-/three-0.187.0.tgz
    integrity sha512-Qiu7R+Cmh8CstZsY1uJOSWnVlfo7ZtNLV7mF8Jltk3LB3AtDu9cRZlcnRKkAk8Y4z6KKw35z7Y7Urd7jWY8etA==
    (npm's; the tarball fetched was checked against it)

`build/` is the package's `build/`; `addons/` is its `examples/jsm/`, only
the files the viewer imports (and what those import). `SHA256SUMS` lists
each: `sha256sum -c SHA256SUMS` here says whether one was changed.

To move to another version: fetch its tarball, check npm's integrity,
copy the same files, write `SHA256SUMS` again, and run
`front/tests/viewer.sh`.
