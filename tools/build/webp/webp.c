/* SPDX-License-Identifier: MIT */
#include <limits.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

#include <webp/decode.h>
#include <webp/demux.h>

#if defined(_WIN32)
#define NC_WEBP_EXPORT __declspec(dllexport)
#else
#define NC_WEBP_EXPORT __attribute__((visibility("default")))
#endif

enum { NC_WEBP_OK, NC_WEBP_BAD_IMAGE, NC_WEBP_TOO_LARGE, NC_WEBP_NO_MEMORY };

typedef struct {
  WebPDemuxer *demux;
  WebPIterator first;
  int frame_open;
  const uint8_t *bytes;
  size_t size;
  int width, height, channels;
  int x, y, frame_width, frame_height;
} NCWebP;

/* The caller keeps the encoded octets pinned until close. */
NC_WEBP_EXPORT void nodecode_webp_close(NCWebP *image) {
  if (image == NULL) return;
  if (image->frame_open) WebPDemuxReleaseIterator(&image->first);
  if (image->demux != NULL) WebPDemuxDelete(image->demux);
  free(image);
}

NC_WEBP_EXPORT NCWebP *nodecode_webp_open(
    const uint8_t *src, uint64_t size, uint64_t max_pixels,
    int *width, int *height, int *channels, int *status) {
  *status = NC_WEBP_BAD_IMAGE;
  if (size < 20 || size > SIZE_MAX ||
      memcmp(src, "RIFF", 4) || memcmp(src + 8, "WEBP", 4) ||
      (memcmp(src + 12, "VP8 ", 4) && memcmp(src + 12, "VP8L", 4) &&
       memcmp(src + 12, "VP8X", 4))) return NULL;

  WebPBitstreamFeatures canvas;
  if (WebPGetFeatures(src, (size_t)size, &canvas) != VP8_STATUS_OK ||
      canvas.width <= 0 || canvas.height <= 0) return NULL;
  *width = canvas.width;
  *height = canvas.height;
  *channels = canvas.has_alpha ? 4 : 3;
  const uint64_t pixels = (uint64_t)canvas.width * canvas.height;
  if (pixels > max_pixels || pixels > SIZE_MAX / *channels ||
      canvas.width > INT_MAX / *channels) {
    *status = NC_WEBP_TOO_LARGE;
    return NULL;
  }

  NCWebP *image = calloc(1, sizeof(*image));
  if (image == NULL) {
    *status = NC_WEBP_NO_MEMORY;
    return NULL;
  }
  image->width = image->frame_width = *width;
  image->height = image->frame_height = *height;
  image->channels = *channels;
  image->bytes = src;
  image->size = (size_t)size;

  if (canvas.has_animation) {
    const WebPData source = {src, (size_t)size};
    image->demux = WebPDemux(&source);
    if (image->demux == NULL ||
        !WebPDemuxGetFrame(image->demux, 1, &image->first)) goto bad;
    image->frame_open = 1;
    const WebPIterator *f = &image->first;
    WebPBitstreamFeatures frame;
    if (!f->complete || f->x_offset < 0 || f->y_offset < 0 ||
        f->width <= 0 || f->height <= 0 ||
        f->width > *width - f->x_offset || f->height > *height - f->y_offset ||
        WebPGetFeatures(f->fragment.bytes, f->fragment.size, &frame) != VP8_STATUS_OK ||
        frame.width != f->width || frame.height != f->height || frame.has_animation) goto bad;
    image->x = f->x_offset;
    image->y = f->y_offset;
    image->frame_width = f->width;
    image->frame_height = f->height;
    image->bytes = f->fragment.bytes;
    image->size = f->fragment.size;
  }
  *status = NC_WEBP_OK;
  return image;

bad:
  nodecode_webp_close(image);
  return NULL;
}

/* Decode into the caller's pinned byte array. A cropped first frame gets
 * its own short-lived buffer; the rest of the canvas stays transparent. */
NC_WEBP_EXPORT int nodecode_webp_decode(const NCWebP *image, uint8_t *out,
                                       uint64_t out_size) {
  const int stride = image->width * image->channels;
  const int frame_stride = image->frame_width * image->channels;
  const size_t size = (size_t)stride * image->height;
  const size_t frame_size = (size_t)frame_stride * image->frame_height;
  if (out_size < size) return 0;

  const int cropped = image->width != image->frame_width ||
                      image->height != image->frame_height;
  uint8_t *pixels = cropped ? malloc(frame_size) : out;
  if (pixels == NULL) return 0;
  uint8_t *decoded = image->channels == 4
      ? WebPDecodeRGBAInto(image->bytes, image->size, pixels, frame_size, frame_stride)
      : WebPDecodeRGBInto(image->bytes, image->size, pixels, frame_size, frame_stride);
  const int ok = decoded != NULL;
  if (cropped) {
    if (ok) {
      for (int row = 0; row < image->frame_height; ++row)
        memcpy(out + (size_t)(image->y + row) * stride + image->x * image->channels,
               pixels + (size_t)row * frame_stride, (size_t)frame_stride);
    }
    free(pixels);
  }
  return ok;
}
