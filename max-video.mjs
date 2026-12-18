// WireCat 0.129.2 only downloads top-level MP4_<height> videos.
// Use its installed client for forwarded video and streaming-only renditions.
import { readFile } from "node:fs/promises";
import { pathToFileURL } from "node:url";

function https(value) {
  return typeof value === "string" && /^https:\/\/[^\s\x00-\x1f]+$/i.test(value);
}

export function rendition(answer) {
  const mp4 = Object.keys(answer)
    .filter(key => /^MP4(?:_\d+)?$/i.test(key) && https(answer[key]))
    .sort((a, b) => Number(b.slice(4)) - Number(a.slice(4)))[0];
  if (mp4) return { url: answer[mp4] };
  const stream = [answer.HLS, answer.DASH].find(https);
  if (stream) return { stream };
  if (https(answer.EXTERNAL)) return { external: answer.EXTERNAL };
  throw new Error("MAX не вернул доступного формата видео");
}

export function selectVideo(messages, messageId, source, index) {
  const outer = messages.find(m => m.id === messageId);
  const item = source === "forward" ? outer?.forwardedFrom : outer;
  const video = item?.attachments.filter(a => a.kind === "video")[index];
  if (!video?.providerRef?.videoId) throw new Error("В сообщении нет ID выбранного видео");
  return video.providerRef.videoId;
}

async function download([program, profile, chatId, messageId, source, index, directory]) {
  const dist = new URL("../", pathToFileURL(program));
  const pkg = JSON.parse(await readFile(new URL("../package.json", dist), "utf8"));
  if (pkg.name !== "@wirecat/max-cli") throw new Error("Нужна npm-версия @wirecat/max-cli");
  const load = path => import(new URL(path, dist));
  const { contextFor } = await load("commands/context.js");
  const { assertReadable } = await load("permissions.js");
  const { attachmentsVideo } = await load("spec/operations/attachments.js");
  const { buildRequest } = await load("spec/define.js");
  const { save } = await load("download.js");
  const ctx = contextFor({ profile, record: false, json: true, noInput: true });
  assertReadable(ctx.settings, "messages.download");
  assertReadable(ctx.settings, "messages.show");
  let client = ctx.createClient();
  let connection = client.server;
  if (!connection) {
    // With --no-serve there is no shared transport on the client.
    await client.close();
    const { Connection } = await load("protocol/connection.js");
    connection = new Connection({ timeoutMs: ctx.settings.timeoutMs });
    client = ctx.createClient({ connection });
  }
  try {
    const messages = await client.messages.around(chatId, messageId, { reactions: false });
    const videoId = selectVideo(messages, messageId, source, Number(index));
    // The accessible message is the one in this chat, even for a forward.
    const request = buildRequest(attachmentsVideo, { chatId, messageId, videoId });
    const result = rendition(await connection.invoke(attachmentsVideo.opcode, request));
    if (!result.url) return result;
    return await save({ kind: "video", url: result.url }, directory, "video", ctx.reach);
  } finally {
    await client.close();
  }
}

if (process.argv[1] && import.meta.url === pathToFileURL(process.argv[1]).href) {
  try {
    const item = await download(process.argv.slice(2));
    console.log(JSON.stringify({ item }));
  } catch (error) {
    // Do not leak signed playback URLs or protocol payloads into *Messages*.
    const message = /^(MAX не вернул|В сообщении нет|Нужна npm-версия)/.test(error.message)
      ? error.message : "WireCat не смог получить видео (" + (error.code || "ошибка клиента") + ")";
    console.error(JSON.stringify({ error: { message } }));
    process.exitCode = 1;
  }
}
