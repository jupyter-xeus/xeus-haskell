/* global createXeusModule, importScripts */

importScripts('/wasm-build/xhaskell-mhs.js');

let server;

const initialize = async () => {
  const wasmResponse = await fetch('/wasm-build/xhaskell-mhs.wasm', {
    cache: 'no-store',
  });
  if (!wasmResponse.ok) {
    throw new Error(`Unable to load xhaskell-mhs.wasm: HTTP ${wasmResponse.status}`);
  }

  const module = await createXeusModule({
    wasmBinary: await wasmResponse.arrayBuffer(),
    locateFile: (filename) => filename === 'libxeus.so'
      ? '/.pixi/envs/wasm-host/lib/libxeus.so' : `/wasm-build/${filename}`,
    print: (message) => console.log(message),
    printErr: (message) => console.error(message),
  });
  const kernel = new module.xkernel();
  server = kernel.get_server();
  kernel.start();
  postMessage({ harness: 'ready' });
};

self.onmessage = async (event) => {
  if (event.data?.harness !== 'request') return;
  try {
    await server.notify_listener(event.data.message);
  } catch (error) {
    postMessage({
      harness: 'failure',
      requestId: event.data.message?.header?.msg_id,
      error: error?.stack || String(error),
    });
  }
};

initialize().catch((error) => {
  postMessage({ harness: 'startup-failure', error: error?.stack || String(error) });
});
