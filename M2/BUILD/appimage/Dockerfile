FROM ubuntu:18.04
ENV DEBIAN_FRONTEND=noninteractive

# the image tells dpkg to skip documentation, which M2 needs
RUN rm -f /etc/dpkg/dpkg.cfg.d/excludes && \
    apt-get update -q && \
    apt-get install -qy --no-install-recommends \
        ca-certificates curl file gpg-agent software-properties-common && \
    add-apt-repository -y ppa:macaulay2/macaulay2 && \
    apt-get update -q && \
    apt-get install -qy --no-install-recommends macaulay2 libopenblas-base \
        4ti2 cohomcalg cohomcalg-common coinor-csdp gfan lrslib msolve nauty \
        normaliz-bin palp topcom

COPY SHA256SUMS /tools/
RUN cd /tools && \
    arch=$(uname -m) && \
    gh=https://github.com && \
    curl -sSfL --remote-name-all \
        $gh/linuxdeploy/linuxdeploy/releases/download/1-alpha-20251107-1/linuxdeploy-$arch.AppImage \
        $gh/AppImage/appimagetool/releases/download/1.9.1/appimagetool-$arch.AppImage \
        $gh/AppImage/type2-runtime/releases/download/20251108/runtime-$arch && \
    grep -- "-$arch" SHA256SUMS | sha256sum -c && \
    chmod +x *.AppImage
