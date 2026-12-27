import rawConfig from '../../site.config.json';

export interface NavItem {
  label: string;
  href: string;
}

export interface NavGroup {
  id: string;
  label: string;
  items: NavItem[];
}

export interface SiteConfig {
  siteName: string;
  homeLabel: string;
  tagline: string;
  assetVersion: string;
  navGroups: NavGroup[];
  footerLinks: NavItem[];
}

export const siteConfig: SiteConfig = rawConfig;
