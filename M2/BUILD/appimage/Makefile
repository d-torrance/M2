always:
	@cat README.md

IMAGE = m2-appimage-build

appimage: .image-built
	docker run --rm -v $(CURDIR):/appimage $(IMAGE) \
		bash -c '/appimage/build-appimage.sh /tmp && \
			install -o $(shell id -u) -g $(shell id -g) \
				-m 755 /tmp/*.AppImage /appimage'

.image-built: Dockerfile SHA256SUMS
	docker build --pull --no-cache -t $(IMAGE) .
	touch $@

clean:
	rm -f .image-built *.AppImage

.PHONY: always appimage clean
