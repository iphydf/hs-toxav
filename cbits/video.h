#ifndef HS_TOXAV_CBITS_VIDEO_H
#define HS_TOXAV_CBITS_VIDEO_H

#include <stdint.h>

typedef struct Hstoxav_Video Hstoxav_Video;

/* Create a libavcodec encoder by name for I420 frames with millisecond
 * timestamps. Returns NULL on error. */
Hstoxav_Video *hstoxav_video_encoder_new(const char *name, int width, int height, int64_t bit_rate, int gop);
/* Create a libavcodec decoder by name that rejects frames over max_pixels.
 * Returns NULL on error. */
Hstoxav_Video *hstoxav_video_decoder_new(const char *name, int64_t max_pixels);
void hstoxav_video_free(Hstoxav_Video *video);

int hstoxav_video_send_frame(Hstoxav_Video *video, const uint8_t *y, const uint8_t *u, const uint8_t *v,
                             int64_t pts, int key);
/* Receive an encoded packet. Returns 0 on success (data stays valid until the
 * next call or free), 1 if no packet is ready, or negative on error. */
int hstoxav_video_receive_packet(Hstoxav_Video *video, const uint8_t **data, int *size, int *key, int64_t *pts);

int hstoxav_video_send_packet(Hstoxav_Video *video, const uint8_t *data, int size, int64_t pts);
/*
 * Receive a decoded frame. Returns 0 on success (planes stay valid until the
 * next call or free), 1 if no frame is ready, 2 for non-I420 output (anything
 * other than YUV420P or YUVJ420P), or negative on error.
 */
int hstoxav_video_receive_frame(Hstoxav_Video *video, int *width, int *height, const uint8_t **y,
                                const uint8_t **u, const uint8_t **v, int *y_stride, int *u_stride,
                                int *v_stride, int64_t *pts);

#endif /* HS_TOXAV_CBITS_VIDEO_H */
