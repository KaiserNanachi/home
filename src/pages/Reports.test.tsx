import { render, screen, waitFor } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { beforeEach, describe, expect, it, vi } from 'vitest';
import { ChildExpPage } from './ChildExpPage';
import { ShumiPage } from './ShumiPage';
import { TopicModelPage } from './TopicModelPage';

vi.mock('@/features/reports/InteractiveMap', () => ({
  InteractiveMap: ({ title, polygonLayers = [], pointLayers = [] }: {
    title: string;
    polygonLayers?: Array<{ name: string; features: unknown[] }>;
    pointLayers?: Array<{ name: string; features: unknown[] }>;
  }) => (
    <div data-testid="mock-map">
      <span>{title}</span>
      <span data-testid="poly-count">
        {polygonLayers.reduce((s, l) => s + l.features.length, 0)}
      </span>
      <span data-testid="point-count">
        {pointLayers.reduce((s, l) => s + l.features.length, 0)}
      </span>
    </div>
  ),
}));

describe('R Markdown migrated report pages', () => {
  beforeEach(() => {
    vi.restoreAllMocks();
  });

  it('renders ShumiPage with KaTeX formulas, fetched map, and searchable DataTable', async () => {
    const user = userEvent.setup();
    vi.stubGlobal(
      'fetch',
      vi.fn(async (url: string | URL) => {
        const s = String(url);
        if (s.includes('shumi-kuril-map.json')) {
          return {
            ok: true,
            json: async () => ({
              bounds: [[43, 141], [54, 156]],
              layerName: 'Kuril Layer',
              features: [{ rings: [], fillColor: '#6666FF', fillOpacity: 0.6, color: '#333', weight: 1, opacity: 0.8, props: [['NAME_2', 'Kuril']] }],
              legends: [],
            }),
          };
        }
        return {
          ok: true,
          json: async () => ({
            columns: ['NAME_1', 'NAME_2', 'year', 'lperarea'],
            rows: [
              ['Amur', 'Arkharinskiy', 1992, 0.2866],
              ['Sakhalin', 'Yuzhno-Kurilskiy', 2010, 1.45],
            ],
          }),
        };
      })
    );

    render(<ShumiPage />);
    expect(screen.getByRole('heading', { level: 1, name: /夜間光データ/ })).toBeInTheDocument();
    await waitFor(() => {
      expect(screen.getByText('Kuril Layer')).toBeInTheDocument();
      expect(screen.getByText('Arkharinskiy')).toBeInTheDocument();
    });
    expect(document.querySelector('.katex')).toBeInTheDocument();

    await user.type(screen.getByLabelText('検索'), 'Sakhalin');
    expect(screen.queryByText('Arkharinskiy')).not.toBeInTheDocument();
    expect(screen.getByText('Yuzhno-Kurilskiy')).toBeInTheDocument();
  });

  it('renders TopicModelPage with all report images, collapsible code, and top_words output', async () => {
    const user = userEvent.setup();
    render(<TopicModelPage />);
    expect(screen.getByRole('heading', { name: 'テキスト分析' })).toBeInTheDocument();
    expect(screen.getAllByRole('img').length).toBeGreaterThanOrEqual(10);
    expect(screen.getByText(/1_juku 2_kenkyu/)).toBeInTheDocument();

    const codeToggle = screen.getByText('結合させて共変量追加');
    await user.click(codeToggle);
    expect(screen.getByText(/prime<-rbind/)).toBeVisible();
  });

  it('renders ChildExpPage loading all 4 maps and sharing combined map5 fetch', async () => {
    const fetchMock = vi.fn(async (url: string | URL) => {
      const s = String(url);
      if (s.includes('hotspot')) {
        return {
          ok: true,
          json: async () => ({
            bounds: [[35.3, 139.5], [35.4, 139.6]],
            polygonLayerName: 'map6',
            pointLayerName: 'sfa',
            polygons: [{ rings: [], fillColor: '#F00', fillOpacity: 0.5, color: 'transparent', weight: 0, opacity: 0, props: [] }],
            points: [{ lat: 35.35, lng: 139.62, radius: 6, fillColor: '#FA0', fillOpacity: 0.8, color: '#333', weight: 1, opacity: 1, props: [] }],
            legends: [],
          }),
        };
      }
      if (s.includes('map5')) {
        return {
          ok: true,
          json: async () => ({
            bounds: [[35.3, 139.5], [35.4, 139.6]],
            legendExp2: { type: 'factor', title: 'exp2', colors: ['#000'], labels: ['0'], opacity: 1 },
            legendExp1: { type: 'factor', title: 'exp1', colors: ['#000'], labels: ['0'], opacity: 1 },
            features: [{ rings: [], fillExp2: '#111', fillExp1: '#222', labelExp2: '1', labelExp1: '2', props: [] }],
          }),
        };
      }
      return {
        ok: true,
        json: async () => ({
          bounds: [[35.3, 139.5], [35.4, 139.6]],
          layerName: 'hamamesh3',
          features: [{ rings: [], fillColor: '#333', fillOpacity: 0.7, color: '#FFF', weight: 0.5, opacity: 0.7, props: [] }],
          legends: [],
        }),
      };
    });
    vi.stubGlobal('fetch', fetchMock);

    render(<ChildExpPage />);
    await waitFor(() => {
      expect(screen.getAllByTestId('mock-map')).toHaveLength(4);
    });
    // map5 JSON is fetched only once and shared between exp2 and exp1 maps
    const map5Calls = fetchMock.mock.calls.filter(c => String(c[0]).includes('childexp-map5.json'));
    expect(map5Calls).toHaveLength(1);
  });
});
