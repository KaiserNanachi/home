import type { ReactNode } from 'react';
import { safeExternalUrl } from '@/lib/security';

interface ExternalLinkProps {
  href: string;
  children: ReactNode;
  className?: string;
}

export function ExternalLink({ href, children, className }: ExternalLinkProps) {
  const safe = safeExternalUrl(href);
  if (!safe) {
    return <span className={className}>{children}</span>;
  }
  return (
    <a href={safe} target="_blank" rel="noopener noreferrer" className={className}>
      {children}
    </a>
  );
}
