import { defineConfig } from 'vite'
import react from '@vitejs/plugin-react'

export default defineConfig({
  plugins: [react()],
  test: {
    environment: 'jsdom',
    // The app builds its API and OIDC URLs from window.location.origin;
    // a fixed page URL lets App.test.jsx assert against known values.
    environmentOptions: {
      jsdom: { url: 'https://app.example.test/' },
    },
    setupFiles: './src/setupTests.js',
  },
})
