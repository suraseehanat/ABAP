import react from '@vitejs/plugin-react';
import { defineConfig, type Plugin } from 'vite';

/** files.json: what a phone keeps to open AMS without a network. UI5 comes in 50 languages and 10 themes, one of each will do. */
const files: Plugin = {
  name: 'files',
  generateBundle(_, bundle) {
    const other = /(?<![/_]th)\.json$/;              // each language and each theme is a .json of its own
    const needed = Object.values(bundle).filter(f => f.type === 'asset' || !other.test(f.facadeModuleId ?? ''));
    const names = needed.map(f => '/' + f.fileName).filter(n => n.startsWith('/assets/'));
    this.emitFile({ type: 'asset', fileName: 'files.json', source: JSON.stringify(names) });
  },
};

export default defineConfig({
  root: 'web',
  plugins: [react(), files],
  build: { outDir: '../dist', emptyOutDir: true, chunkSizeWarningLimit: 4000 },
  server: { proxy: { '/api': 'http://localhost:8080' } },
});
