import { StrictMode } from 'react';
import { createRoot } from 'react-dom/client';
import '@/styles/theme.css';
import { ReticulatePage } from '@/pages/ReticulatePage';

createRoot(document.getElementById('root')!).render(
  <StrictMode>
    <ReticulatePage />
  </StrictMode>
);
