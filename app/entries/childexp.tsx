import { StrictMode } from 'react';
import { createRoot } from 'react-dom/client';
import '@/styles/theme.css';
import 'leaflet/dist/leaflet.css';
import { ChildExpPage } from '@/pages/ChildExpPage';

createRoot(document.getElementById('root')!).render(
  <StrictMode>
    <ChildExpPage />
  </StrictMode>
);
