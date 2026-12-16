// Bound the number of messages in flight even if the main thread stalls.
class Capture extends AudioWorkletProcessor {
  constructor({ processorOptions }) {
    super();
    this.block = new Float32Array(processorOptions.block);
    this.i = 0;
    this.pending = 0;
    this.port.onmessage = () => this.pending--;
  }
  process([channels]) {
    const input = channels[0];
    if (input)
      for (const sample of input) {
        this.block[this.i++] = sample;
        if (this.i === this.block.length) {
          if (this.pending < 4) {
            this.port.postMessage(this.block);
            this.pending++;
          }
          this.i = 0;
        }
      }
    return true;
  }
}
registerProcessor('capture', Capture);
