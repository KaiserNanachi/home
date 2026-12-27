import rawData from './constitutions.json';

export interface ConstitutionSource {
  label: string;
  url: string;
}

export interface ConstitutionExcerpt {
  id: string;
  article: string;
  title: string;
  themes: string[];
  original: string;
  translation: string;
  ipa?: string;
  pinyin?: string;
  reading?: string;
  scopeNote?: string;
  sourceUrl?: string;
}

export interface ConstitutionCountry {
  id: string;
  name: string;
  englishName: string;
  code: string;
  language: string;
  lang: string;
  documentTitle: string;
  pronunciationNote?: string;
  contextNote?: string;
  sources: ConstitutionSource[];
  excerpts: ConstitutionExcerpt[];
}

export interface ConstitutionsDataset {
  verifiedOn: string;
  countries: ConstitutionCountry[];
}

export const CONSTITUTIONS_DATA: ConstitutionsDataset = rawData as ConstitutionsDataset;
