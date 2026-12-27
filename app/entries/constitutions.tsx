import { StrictMode } from 'react';
import { createRoot } from 'react-dom/client';
import '@/styles/theme.css';
import { ConstitutionsPage } from '@/pages/ConstitutionsPage';

createRoot(document.getElementById('root')!).render(
  <StrictMode>
    <ConstitutionsPage />
  </StrictMode>
);
