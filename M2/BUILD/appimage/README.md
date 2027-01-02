# Building a Macaulay2 AppImage

This directory contains scripts for building a Macaulay2
[AppImage](https://appimage.org/), a single executable file that runs on most
Linux distributions without being installed.  To get started, run:

```
make appimage
```

Nothing is compiled.  The AppImage is assembled in a Docker container from the
Ubuntu 18.04 packages of Macaulay2 and the programs it calls in the
[Macaulay2 PPA](https://launchpad.net/~macaulay2/+archive/ubuntu/macaulay2), so
it contains the latest release there and runs on systems with glibc 2.27 or
later.  It is built for the architecture of the host (x86_64 or aarch64).

The container image is reused by later builds.  Run `make clean` first to pick
up new packages from the PPA.

This can also be automated on GitHub using the "Build AppImages" workflow.

# Using the AppImage

```
chmod +x Macaulay2-*.AppImage
./Macaulay2-*.AppImage
```

If FUSE isn't available, add `--appimage-extract-and-run` as the first argument.

# Limitations

* The `Python` package isn't supported.
* Links in the documentation of packages installed by the user may point inside
  the AppImage, which is mounted in a different place each time it's run.
