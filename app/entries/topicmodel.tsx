import { StrictMode } from 'react';
import { createRoot } from 'react-dom/client';
import '@/styles/theme.css';
import { TopicModelPage } from '@/pages/TopicModelPage';

createRoot(document.getElementById('root')!).render(
  <StrictMode>
    <TopicModelPage />
  </StrictMode>
);
