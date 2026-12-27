import path from 'node:path';
import { fileURLToPath } from 'node:url';
import react from '@vitejs/plugin-react';
import tailwindcss from '@tailwindcss/vite';
import { defineConfig } from 'vite';

const __dirname = path.dirname(fileURLToPath(import.meta.url));

export default defineConfig({
  root: path.resolve(__dirname, 'app'),
  base: './',
  publicDir: path.resolve(__dirname, 'public'),
  resolve: {
    alias: {
      '@': path.resolve(__dirname, 'src'),
    },
  },
  plugins: [react(), tailwindcss()],
  build: {
    outDir: path.resolve(__dirname, 'docs'),
    emptyOutDir: true,
    sourcemap: false,
    rollupOptions: {
      input: {
        index: path.resolve(__dirname, 'app/index.html'),
        mrp: path.resolve(__dirname, 'app/mrp.html'),
        reticulate: path.resolve(__dirname, 'app/reticulate.html'),
        shumi: path.resolve(__dirname, 'app/shumi.html'),
        topicmodel: path.resolve(__dirname, 'app/topicmodel.html'),
        childexp: path.resolve(__dirname, 'app/childexp.html'),
        chinese: path.resolve(__dirname, 'app/learning/chinese.html'),
        statistics: path.resolve(__dirname, 'app/learning/statistics-pre1-interactive.html'),
        constitutions: path.resolve(__dirname, 'app/learning/constitutions.html'),
      },
    },
  },
});
