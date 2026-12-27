import { StrictMode } from 'react';
import { createRoot } from 'react-dom/client';
import '@/styles/theme.css';
import { StatisticsPage } from '@/pages/StatisticsPage';

createRoot(document.getElementById('root')!).render(
  <StrictMode>
    <StatisticsPage />
  </StrictMode>
);
