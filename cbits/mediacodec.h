#ifndef HS_TOXAV_CBITS_MEDIACODEC_H
#define HS_TOXAV_CBITS_MEDIACODEC_H

#include <stdint.h>

typedef struct Hstoxav_MediaCodec Hstoxav_MediaCodec;

/*
 * Create an Android MediaCodec encoder for the given MIME type. It accepts I420
 * frames with millisecond timestamps. If no compatible encoder can be started,
 * this returns NULL and writes the error to `why` (or leaves it empty if
 * allocation fails). Android versions before 9 are not supported because they
 * don't expose the input buffer layout.
 */
Hstoxav_MediaCodec *hstoxav_mediacodec_encoder_new(const char *mime, int width, int height, int bit_rate,
                                                   int gop, char *why, int why_size);
void hstoxav_mediacodec_free(Hstoxav_MediaCodec *codec);

/* Write the encoder name and input frame layout to `text`. */
void hstoxav_mediacodec_describe(const Hstoxav_MediaCodec *codec, char *text, int size);

/* Write the last error message to `text`. */
void hstoxav_mediacodec_error(const Hstoxav_MediaCodec *codec, char *text, int size);

/* Set the target bit rate in bits per second. Returns 0 on success, or negative
 * on error. */
int hstoxav_mediacodec_set_bit_rate(Hstoxav_MediaCodec *codec, int bit_rate);

/* Queue an I420 frame for encoding. Returns 0 if the frame was queued, 1 if the
 * encoder is busy and skipped it, or negative on error. */
int hstoxav_mediacodec_send_frame(Hstoxav_MediaCodec *codec, const uint8_t *y, const uint8_t *u, const uint8_t *v,
                                  int64_t pts, int key);
/* Receive an encoded frame. Returns 0 on success (data stays valid until the
 * next call or free), 1 if no frame is ready, or negative on error. Saved
 * parameter sets are prepended to key frames that don't start with them. */
int hstoxav_mediacodec_receive_packet(Hstoxav_MediaCodec *codec, const uint8_t **data, int *size, int *key,
                                      int64_t *pts);

#endif /* HS_TOXAV_CBITS_MEDIACODEC_H */
