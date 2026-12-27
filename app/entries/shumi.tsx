import { StrictMode } from 'react';
import { createRoot } from 'react-dom/client';
import '@/styles/theme.css';
import 'katex/dist/katex.min.css';
import 'leaflet/dist/leaflet.css';
import { ShumiPage } from '@/pages/ShumiPage';

createRoot(document.getElementById('root')!).render(
  <StrictMode>
    <ShumiPage />
  </StrictMode>
);
