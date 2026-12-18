import test from "node:test";
import assert from "node:assert/strict";
import { rendition, selectVideo } from "../max-video.mjs";

test("select a video within the requested message, preserving long IDs", () => {
  const video = videoId => ({ kind: "video", providerRef: { videoId } });
  const id = "12345678901234567890";
  const messages = [
    { id: "12345678901234567891", attachments: [video("other")] },
    {
      id, attachments: [{ kind: "photo" }, video("one"), video("two")],
      forwardedFrom: { id: "3", attachments: [video("forwarded")] }
    }
  ];
  assert.equal(selectVideo(messages, id, "direct", 1), "two");
  assert.equal(selectVideo(messages, id, "forward", 0), "forwarded");
  assert.throws(() => selectVideo(messages, id, "direct", 2));
  assert.throws(() => selectVideo(messages, "3", "direct", 0));
});

test("prefer the largest MP4, then streams, then an external link", () => {
  const media = {
    MP4_360: "https://example.org/360.mp4", MP4_1080: "https://example.org/1080.mp4",
    HLS: "https://example.org/video.m3u8", DASH: "https://example.org/video.mpd",
    EXTERNAL: "https://example.org/video"
  };
  assert.deepEqual(rendition(media), { url: media.MP4_1080 });
  assert.deepEqual(rendition({ HLS: media.HLS, DASH: media.DASH }), { stream: media.HLS });
  assert.deepEqual(rendition({ DASH: media.DASH }), { stream: media.DASH });
  assert.deepEqual(rendition({ EXTERNAL: media.EXTERNAL }), { external: media.EXTERNAL });
  assert.throws(() => rendition({ HLS: "https://example.org/a\nfile:///other" }));
  assert.throws(() => rendition({ MP4_720: "file:///other", DASH: "http://example.org" }));
});
