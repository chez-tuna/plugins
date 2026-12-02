class Chunker extends AudioWorkletProcessor {
  constructor(options) {
    super(options);
    this.frames = Math.max(128, options.processorOptions.frames);
    this.chunk = new Float32Array(this.frames);
    this.filled = 0;
  }

  process(inputs) {
    const input = inputs[0]?.[0];
    if (input === undefined) return true;
    let at = 0;
    while (at < input.length) {
      const n = Math.min(input.length - at, this.frames - this.filled);
      this.chunk.set(input.subarray(at, at + n), this.filled);
      this.filled += n;
      at += n;
      if (this.filled === this.frames) {
        this.port.postMessage(this.chunk, [this.chunk.buffer]);
        this.chunk = new Float32Array(this.frames);
        this.filled = 0;
      }
    }
    return true;
  }
}

registerProcessor("tuna-voice", Chunker);
