import { WASI, File, OpenFile, ConsoleStdout } from '@bjorn3/browser_wasi_shim'

export type Result = { status: string, result: string }

// rzk-js/build-wasm.sh produces the reactor and its JSFFI glue in public/.
type RzkExports = {
  rzkVersion: () => Promise<string>
  rzkTypecheck: (source: string) => Promise<string>
}

let loading: Promise<RzkExports> | null = null

async function load(): Promise<RzkExports> {
  const base = import.meta.env.BASE_URL

  // The JSFFI glue is a generated ESM module served from /public. Vite forbids
  // importing /public files from source, so fetch it as text and import it via
  // a blob URL, which sits outside Vite's module graph.
  const glueSource = await (await fetch(base + 'rzk-js.ghc_wasm_jsffi.js')).text()
  const glueUrl = URL.createObjectURL(new Blob([glueSource], { type: 'text/javascript' }))
  let ghc_wasm_jsffi
  try {
    ghc_wasm_jsffi = (await import(/* @vite-ignore */ glueUrl)).default
  } finally {
    URL.revokeObjectURL(glueUrl)
  }

  // A reactor needs stdin and (unused) stdout/stderr file descriptors.
  const fds = [
    new OpenFile(new File([])),
    ConsoleStdout.lineBuffered(() => { }),
    ConsoleStdout.lineBuffered(() => { }),
  ]
  const wasi = new WASI(['rzk-js.wasm'], [], fds)

  const module = await WebAssembly.compile(await (await fetch(base + 'rzk-js.wasm')).arrayBuffer())
  // The JSFFI glue and the instance are mutually recursive: the glue's imports
  // read the instance's exports, so pass a reference object and fill it after.
  const exportsRef: Record<string, unknown> = {}
  const instance = await WebAssembly.instantiate(module, {
    wasi_snapshot_preview1: wasi.wasiImport,
    ghc_wasm_jsffi: ghc_wasm_jsffi(exportsRef),
  })
  Object.assign(exportsRef, instance.exports)
  wasi.initialize(instance as unknown as {
    exports: { memory: WebAssembly.Memory, _initialize: () => unknown }
  })

  return instance.exports as unknown as RzkExports
}

function initRzk(): Promise<RzkExports> {
  if (!loading) loading = load()
  return loading
}

export async function version(): Promise<string> {
  const core = await initRzk()
  return core.rzkVersion()
}

export async function typecheck(input: string): Promise<Result> {
  const core = await initRzk()
  const json = await core.rzkTypecheck(input)
  return JSON.parse(json) as Result
}
