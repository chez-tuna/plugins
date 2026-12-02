import { send, upload, define } from "tuna";

const constraints = { audio: { channelCount: 1, echoCancellation: true, noiseSuppression: true } };

let capture = null;
// The number of the capture being opened, so an open the browser answers
// after a newer start or a stop gives up.
let opening = 0;
let prepared = null;

function errorName(error) {
  const name = error?.name;
  return typeof name === "string" && /^[A-Za-z]{1,64}$/.test(name) ? name : "Error";
}

function fail(number, problem, name) {
  if (opening === number) opening = 0;
  send(name === undefined ? { type: "voice-problem", capture: number, problem }
                          : { type: "voice-problem", capture: number, problem, name });
}

function stopTracks(stream) {
  for (const track of stream.getTracks()) track.stop();
}

function release(c) {
  c.node.port.onmessage = null;
  stopTracks(c.stream);
  void c.context.close();
}

function dropPrepared() {
  removeEventListener("keydown", dropPrepared, true);
  removeEventListener("pointerdown", dropPrepared, true);
  if (prepared === null) return;
  const stream = prepared;
  prepared = null;
  stream.then(stopTracks, () => {});
}

// Safari asks again for the microphone when capture starts outside a
// user gesture after a pause, so a gesture handler calls this first and
// the next start uses the stream it opened. A key or a tap that starts
// no capture ends it.
export function prepare() {
  if (prepared !== null || capture !== null || navigator.mediaDevices?.getUserMedia === undefined) return;
  prepared = navigator.mediaDevices.getUserMedia(constraints);
  setTimeout(() => {
    if (prepared === null) return;
    addEventListener("keydown", dropPrepared, true);
    addEventListener("pointerdown", dropPrepared, true);
  }, 0);
}

function takePrepared() {
  removeEventListener("keydown", dropPrepared, true);
  removeEventListener("pointerdown", dropPrepared, true);
  const stream = prepared;
  prepared = null;
  return stream ?? navigator.mediaDevices.getUserMedia(constraints);
}

// Firefox cannot connect a microphone to a context at another rate than
// its own, so the context falls back to the browser's rate.
function openContext(stream, rate) {
  try {
    const context = new AudioContext({ sampleRate: rate });
    try {
      return [context, context.createMediaStreamSource(stream)];
    } catch (error) {
      void context.close();
      throw error;
    }
  } catch {
    const context = new AudioContext();
    return [context, context.createMediaStreamSource(stream)];
  }
}

// The microphone opens before the AudioContext is made, since WebKit lets
// a context start without a gesture only while the page captures.
async function open(start) {
  const number = start.capture;
  opening = number;
  if (capture !== null) {
    release(capture);
    capture = null;
  }
  if (!window.isSecureContext) {
    dropPrepared();
    return fail(number, "insecure");
  }
  if (navigator.mediaDevices?.getUserMedia === undefined || typeof AudioWorkletNode === "undefined") {
    return fail(number, "unavailable");
  }
  let stream;
  try {
    stream = await takePrepared();
  } catch (error) {
    const name = errorName(error);
    if (name === "NotAllowedError" || name === "SecurityError") return fail(number, "denied", name);
    if (name === "NotFoundError" || name === "OverconstrainedError") return fail(number, "no-microphone", name);
    return fail(number, "error", name);
  }
  if (opening !== number) {
    stopTracks(stream);
    return;
  }
  let context = null;
  try {
    const [opened, source] = openContext(stream, start.rate);
    context = opened;
    await context.audioWorklet.addModule(new URL("./voice-worklet.js", import.meta.url));
    await context.resume();
    if (opening !== number) {
      stopTracks(stream);
      void context.close();
      return;
    }
    const node = new AudioWorkletNode(context, "tuna-voice", {
      numberOfInputs: 1,
      numberOfOutputs: 1,
      channelCount: 1,
      channelCountMode: "explicit",
      processorOptions: { frames: Math.round((context.sampleRate * start.chunk) / start.rate) },
    });
    const resampler = new Resampler(context.sampleRate, start.rate);
    node.port.onmessage = (event) => queue(number, resampler.push(event.data));
    source.connect(node);
    // The node's output is silence; connecting it keeps the graph pulling it.
    node.connect(context.destination);
    opening = 0;
    capture = { number, stream, context, node };
    for (const track of stream.getAudioTracks()) {
      track.addEventListener("ended", () => {
        if (capture?.number !== number) return;
        release(capture);
        capture = null;
        fail(number, "ended");
      });
    }
  } catch (error) {
    stopTracks(stream);
    if (context !== null) void context.close();
    if (opening === number) fail(number, "error", errorName(error));
  }
}

define("voice-start", (start) => {
  void open(start);
});

// Tuna waits for the empty chunk that ends a capture's audio, so a stop
// sends one even when the capture was still opening.
define("voice-stop", (number) => {
  dropPrepared();
  if (capture?.number === number) {
    release(capture);
    capture = null;
    queue(number, null);
  } else if (opening === number) {
    opening = 0;
    queue(number, null);
  }
});

// One upload at a time, so chunks arrive in order.
let waiting = [];
let sending = false;

function queue(number, samples) {
  if (samples !== null && samples.length === 0) return;
  waiting.push({ number, samples });
  if (!sending) void sendWaiting();
}

function chunk(number, parts) {
  const count = parts.reduce((sum, samples) => sum + samples.length, 0);
  const bytes = new Uint8Array(4 + count * 4);
  const view = new DataView(bytes.buffer);
  view.setUint32(0, number, true);
  let offset = 4;
  for (const samples of parts) {
    for (const sample of samples) {
      view.setFloat32(offset, sample, true);
      offset += 4;
    }
  }
  return bytes;
}

async function post(bytes) {
  try {
    await upload("voice", bytes);
  } catch {
    // An upload is not sent again: audio is better lost than late.
  }
}

// Tuna waits for the end of a capture's audio, which is no audio, so it
// is sent again until an answer that is no server failure comes.
async function postEnd(bytes) {
  for (let delay = 250; ; delay = Math.min(delay * 2, 5000)) {
    try {
      if ((await upload("voice", bytes)).status < 500) return;
    } catch {}
    await new Promise((resolve) => setTimeout(resolve, delay));
  }
}

async function sendWaiting() {
  sending = true;
  while (waiting.length > 0) {
    const number = waiting[0].number;
    const parts = [];
    let end = false;
    while (!end && waiting.length > 0 && waiting[0].number === number) {
      const item = waiting.shift();
      if (item.samples === null) end = true;
      else parts.push(item.samples);
    }
    if (parts.length > 0) await post(chunk(number, parts));
    if (end) await postEnd(chunk(number, []));
  }
  sending = false;
}

class Resampler {
  constructor(from, to) {
    this.step = from / to;
    this.position = 0;
    this.previous = 0;
  }

  push(input) {
    if (this.step === 1 || input.length === 0) return input;
    const output = [];
    let p = this.position;
    while (p < input.length) {
      const i = Math.floor(p);
      const a = i === 0 ? this.previous : input[i - 1];
      const b = input[i];
      output.push(a + (b - a) * (p - i));
      p += this.step;
    }
    this.position = p - input.length;
    this.previous = input[input.length - 1];
    return Float32Array.from(output);
  }
}
