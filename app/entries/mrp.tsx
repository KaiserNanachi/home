import { StrictMode } from 'react';
import { createRoot } from 'react-dom/client';
import '@/styles/theme.css';
import { MrpPage } from '@/pages/MrpPage';

createRoot(document.getElementById('root')!).render(
  <StrictMode>
    <MrpPage />
  </StrictMode>
);
