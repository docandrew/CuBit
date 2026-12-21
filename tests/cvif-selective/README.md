# Selective CVIF embedding

This Linux-hosted prototype builds one private stock pack per executable.
It uses the ordinary Ada draw calls, 64-bit handles and raster cache. A full
build supports arbitrary names. A selective build retains typed constants
and any additional names requested at build time. The stock identifiers in
a given binary are local to that binary. Persist and exchange names.

## Run the comparison

From the repository root in the Nix development shell, run

```sh
make -C userspace/rust fonts-host
bash tests/cvif-selective/run.sh
```

The playback app uses five stock constants directly. A separate package
supplies Record. The other executable is a file preview using ten stock sheets and explicit ribbons.
The two programs share the same discovery build directory. Each final
build has an independent source and object directory.

The runner compares the rendered pixels for both apps, counts decodes
across 10,000 repeated paints, and checks that the six controls work with
and without a seventh icon requested by name. It inspects each executable
for one read-only copy of its pack. It also checks invalid binder input
and a misspelled extra icon name.

## How selection works

1. [The generator](../../tools/select_stock_icons.py) reads the checked-in
   default pack. With `--full`, it emits the complete catalog and its Ada
   constants into a private GPR source directory. The [GPR project](selective.gpr)
   extends the host project to override the two stock units. The
   [GNAT wrapper](../../tools/cvif_embed/cubit-ui-symbols.ads) includes
   `stock.cvif` using [External_Initialization](https://docs.adacore.com/live/wave/gnat_rm/html/gnat_rm/gnat_rm/gnat_language_extensions.html#external-initialization-aspect).
   A checked byte layout and a read-only overlay give the codec a zero-based
   view of the string. The underlying object has library lifetime.
2. Compile and bind the program against the full declarations. For the
   comparison we also link and run this version to obtain reference pixels.
3. With `--binder`, read the object list from GNAT's binder output and
   inspect the undefined stock constant symbols in just those objects with
   `nm -u`. This includes helper units, even when the main program has no
   direct stock references. The generator copies the corresponding records
   into a canonical CVIF pack and regenerates the constants with dense
   indexes. A missing typed declaration fails the final compilation.
4. Build again with the private source directory and fresh object directory.
   The runtime decodes from embedded bytes just as it does in the full build.

For example, after the comparison has created the full binder output, run

```sh
cd tests/cvif-selective
python3 -B ../../tools/select_stock_icons.py \\
    --binder build/full/obj/b__playback.adb --include sweep build/extra/art
gprbuild -p -P selective.gpr -XCVIF_MODE=extra playback.adb
```

Use repeated `--include` arguments for known runtime names. An omitted name
resolves to `No_Icon`. Use `--full` for user-authored diagrams, scriptable
icon pickers or arbitrary CCL lookups. Custom registrations are independent.

## Boundaries

- Selection operates at the object level. A referenced unit can retain
  icons from code paths that never execute. Optimization, LTO, archives,
  stripped files and other compilers may change which symbols are visible.
  This pilot uses GNAT 15.3, ordinary unstripped Ada objects and GNU nm.
- The two builds must use the same source revision and configuration.
  A production builder should track the binder, input objects and pack as
  dependencies and select before linking. No process scans its own binary
  at startup.
- This is an opt-in GPR prototype. Native ccl-build, the standard toolkit
  build and the staged icon commit have not switched to this packaging.
  The paint timer excludes program launch, window presentation and input.
