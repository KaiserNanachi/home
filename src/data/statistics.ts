import rawData from './statistics-data.json';

export type StatSection = [string, string, string, string?, string?];

export interface StatChapter {
  id: string;
  group: string;
  title: string;
  lead: string;
  lab: string;
  extraLab?: string;
  terms: string;
  goal: string;
  example: string;
  sections: StatSection[];
  pitfall: string;
  source: string[];
  scope?: 'new';
}

export interface StatQuestion {
  id: string;
  m: string;
  type: 'mc' | 'num';
  t: string;
  o?: string[];
  a: number;
  tol?: number;
  e: string;
  h: string;
}

export interface StatSource {
  id: string;
  name: string;
  url: string;
  quote: string;
  location: string;
  note: string;
}

export interface StatDataset {
  M: StatChapter[];
  Q: StatQuestion[];
  SOURCES: StatSource[];
}

export const STAT_DATA: StatDataset = rawData as StatDataset;
