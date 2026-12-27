import { useEffect, useRef } from 'react';
import L from 'leaflet';

export type PopupProps = Array<[string, string]>;

export interface MapPolygonFeature {
  rings: number[][][][]; // Polygon[] -> Ring[] -> [lat, lng][]
  fillColor: string;
  fillOpacity: number;
  color: string;
  weight: number;
  opacity: number;
  label?: string;
  props: PopupProps;
}

export interface MapPointFeature {
  lat: number;
  lng: number;
  radius: number;
  fillColor: string;
  fillOpacity: number;
  color: string;
  weight: number;
  opacity: number;
  label?: string;
  props: PopupProps;
}

export type MapLegend =
  | {
      type: 'numeric';
      title: string;
      gradient: string;
      labels: string[];
      naColor?: string | null;
      naLabel?: string | null;
      opacity: number;
    }
  | {
      type: 'factor';
      title: string;
      colors: string[];
      labels: string[];
      naColor?: string | null;
      naLabel?: string | null;
      opacity: number;
    };

export interface InteractiveMapProps {
  bounds: [[number, number], [number, number]];
  polygonLayers?: Array<{ name: string; features: MapPolygonFeature[] }>;
  pointLayers?: Array<{ name: string; features: MapPointFeature[] }>;
  legends?: MapLegend[];
  height?: number;
  title: string;
}

/**
 * Build a strictly textContent-based DOM popup table (zero HTML string injection).
 */
function buildPopupElement(props: PopupProps): HTMLElement {
  const wrapper = document.createElement('div');
  wrapper.className = 'mapview-popup-scroll';
  const table = document.createElement('table');
  table.className = 'mapview-popup-table';
  const tbody = document.createElement('tbody');
  for (const [key, val] of props) {
    const tr = document.createElement('tr');
    const th = document.createElement('th');
    th.scope = 'row';
    th.textContent = key;
    const td = document.createElement('td');
    td.textContent = val;
    tr.append(th, td);
    tbody.append(tr);
  }
  table.append(tbody);
  wrapper.append(table);
  return wrapper;
}

const GRADIENT_STOP_RE = /^#[0-9A-Fa-f]{3,8}(?:\s+\d+(?:\.\d+)?%)?(?:\s*,\s*#[0-9A-Fa-f]{3,8}(?:\s+\d+(?:\.\d+)?%)?)*$/;

export function InteractiveMap({
  bounds,
  polygonLayers = [],
  pointLayers = [],
  legends = [],
  height = 480,
  title,
}: InteractiveMapProps) {
  const containerRef = useRef<HTMLDivElement | null>(null);
  const mapRef = useRef<L.Map | null>(null);

  useEffect(() => {
    const container = containerRef.current;
    if (!container) return;

    const map = L.map(container, {
      preferCanvas: true,
      scrollWheelZoom: false,
    });
    mapRef.current = map;

    const baseLayers: Record<string, L.TileLayer> = {
      'CartoDB Positron': L.tileLayer('https://{s}.basemaps.cartocdn.com/light_all/{z}/{x}/{y}{r}.png', {
        attribution: '&copy; OpenStreetMap contributors &copy; CARTO',
        subdomains: 'abcd',
        maxZoom: 19,
      }),
      OpenStreetMap: L.tileLayer('https://{s}.tile.openstreetmap.org/{z}/{x}/{y}.png', {
        attribution: '&copy; OpenStreetMap contributors',
        maxZoom: 19,
      }),
      'Esri WorldImagery': L.tileLayer(
        'https://server.arcgisonline.com/ArcGIS/rest/services/World_Imagery/MapServer/tile/{z}/{y}/{x}',
        {
          attribution: 'Tiles &copy; Esri',
          maxZoom: 18,
        }
      ),
      'CartoDB DarkMatter': L.tileLayer('https://{s}.basemaps.cartocdn.com/dark_all/{z}/{x}/{y}{r}.png', {
        attribution: '&copy; OpenStreetMap contributors &copy; CARTO',
        subdomains: 'abcd',
        maxZoom: 19,
      }),
    };
    baseLayers['CartoDB Positron']!.addTo(map);

    const overlays: Record<string, L.LayerGroup> = {};

    for (const layerDef of polygonLayers) {
      const group = L.layerGroup();
      for (const feat of layerDef.features) {
        const latlngs = feat.rings.map(poly => poly.map(ring => ring.map(([lat, lng]) => [lat!, lng!] as [number, number])));
        const shape = L.polygon(latlngs, {
          stroke: feat.color !== 'transparent' && feat.weight > 0,
          color: feat.color,
          weight: feat.weight,
          opacity: feat.opacity,
          fill: true,
          fillColor: feat.fillColor,
          fillOpacity: feat.fillOpacity,
        });
        if (feat.props.length > 0) {
          shape.bindPopup(() => buildPopupElement(feat.props), { maxWidth: 320 });
        }
        if (feat.label) {
          shape.bindTooltip(feat.label, { sticky: true });
        }
        shape.addTo(group);
      }
      group.addTo(map);
      overlays[layerDef.name] = group;
    }

    for (const layerDef of pointLayers) {
      const group = L.layerGroup();
      for (const pt of layerDef.features) {
        const marker = L.circleMarker([pt.lat, pt.lng], {
          radius: pt.radius,
          stroke: true,
          color: pt.color,
          weight: pt.weight,
          opacity: pt.opacity,
          fill: true,
          fillColor: pt.fillColor,
          fillOpacity: pt.fillOpacity,
        });
        if (pt.props.length > 0) {
          marker.bindPopup(() => buildPopupElement(pt.props), { maxWidth: 320 });
        }
        if (pt.label) {
          marker.bindTooltip(pt.label, { direction: 'top' });
        }
        marker.addTo(group);
      }
      group.addTo(map);
      overlays[layerDef.name] = group;
    }

    L.control.scale({ imperial: false }).addTo(map);
    L.control.layers(baseLayers, overlays, { collapsed: true }).addTo(map);
    map.fitBounds(bounds, { padding: [12, 12] });

    return () => {
      map.remove();
      mapRef.current = null;
    };
  }, [bounds, polygonLayers, pointLayers]);

  return (
    <div className="my-5 overflow-hidden rounded-xl border border-border bg-surface shadow-sm">
      <div className="flex flex-wrap items-center justify-between gap-2 border-b border-border bg-paper/70 px-4 py-2 text-xs">
        <span className="font-semibold text-ink">{title}</span>
        <button
          type="button"
          onClick={() => mapRef.current?.fitBounds(bounds, { padding: [12, 12] })}
          className="cursor-pointer rounded border border-border-strong bg-surface px-2.5 py-1 font-semibold text-ink hover:bg-subtle"
        >
          全体表示に戻す
        </button>
      </div>

      <div className="relative">
        <div
          ref={containerRef}
          aria-label={title}
          style={{ height }}
          className="w-full bg-subtle"
        />

        {legends.length > 0 && (
          <div className="pointer-events-none absolute right-2.5 bottom-2.5 z-[400] flex flex-col gap-2">
            {legends.map((leg, idx) => (
              <div
                key={idx}
                className="rounded-lg border border-border-strong bg-surface/95 px-3 py-2 text-[11px] text-ink shadow-sm backdrop-blur"
              >
                {leg.title && <div className="mb-1 font-bold">{leg.title}</div>}
                {leg.type === 'numeric' && GRADIENT_STOP_RE.test(leg.gradient) ? (
                  <div className="flex items-center gap-2">
                    <div
                      className="h-24 w-3.5 rounded-sm border border-border"
                      style={{
                        background: `linear-gradient(to top, ${leg.gradient})`,
                        opacity: leg.opacity,
                      }}
                    />
                    <div className="flex h-24 flex-col justify-between text-[10px] font-mono text-muted">
                      {[...leg.labels].reverse().map((lbl, lIdx) => (
                        <span key={lIdx}>{lbl}</span>
                      ))}
                    </div>
                  </div>
                ) : leg.type === 'factor' ? (
                  <div className="space-y-1">
                    {leg.labels.map((lbl, lIdx) => (
                      <div key={lIdx} className="flex items-center gap-1.5">
                        <span
                          className="inline-block h-3 w-3 rounded-sm border border-border-strong"
                          style={{ backgroundColor: leg.colors[lIdx] ?? '#999', opacity: leg.opacity }}
                        />
                        <span>{lbl}</span>
                      </div>
                    ))}
                  </div>
                ) : null}
              </div>
            ))}
          </div>
        )}
      </div>
      <p className="border-t border-border bg-paper/50 px-4 py-1.5 text-[11px] text-muted">
        図形をクリックすると詳細属性を表示します。タイル地図の読み込みにはインターネット接続が必要です。
      </p>
    </div>
  );
}
