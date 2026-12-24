import { cpSync } from 'node:fs'
import { defineConfig } from 'vite'
import react from '@vitejs/plugin-react-swc'

const ASSET_URL = process.env.ASSET_URL || '/';

// Serve the same JuliaMono font and licence as the docs in dev and production.
cpSync(
  new URL('../docs/overrides/assets/fonts/juliamono/', import.meta.url),
  new URL('./public/juliamono/', import.meta.url),
  { recursive: true }
)

// https://vitejs.dev/config/
export default defineConfig({
  plugins: [react()],
  base: ASSET_URL
})
