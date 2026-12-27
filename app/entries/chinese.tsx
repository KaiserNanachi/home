import { StrictMode } from 'react';
import { createRoot } from 'react-dom/client';
import '@/styles/theme.css';
import { ChinesePage } from '@/pages/ChinesePage';

createRoot(document.getElementById('root')!).render(
  <StrictMode>
    <ChinesePage />
  </StrictMode>
);
