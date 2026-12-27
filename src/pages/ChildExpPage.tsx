import { useEffect, useMemo, useState } from 'react';
import { CodeBlock } from '@/components/CodeBlock';
import {
  InteractiveMap,
  type MapLegend,
  type MapPointFeature,
  type MapPolygonFeature,
  type PopupProps,
} from '@/features/reports/InteractiveMap';
import { ReportLayout, type TocItem } from '@/features/reports/ReportLayout';
import { resolveRelativeUrl } from '@/lib/security';

interface HotspotData {
  bounds: [[number, number], [number, number]];
  polygonLayerName: string;
  pointLayerName: string;
  polygons: MapPolygonFeature[];
  points: MapPointFeature[];
  legends: MapLegend[];
}

interface CombinedMap5Data {
  bounds: [[number, number], [number, number]];
  legendExp2: MapLegend;
  legendExp1: MapLegend;
  features: Array<{
    rings: number[][][][];
    fillExp2: string;
    fillExp1: string;
    labelExp2: string;
    labelExp1: string;
    props: PopupProps;
  }>;
}

interface MeshData {
  bounds: [[number, number], [number, number]];
  layerName: string;
  features: MapPolygonFeature[];
  legends: MapLegend[];
}

const TOC: TocItem[] = [
  { id: 'hotspot', label: 'ホットスポット', level: 2 },
  { id: 'age-17-20', label: '現17-20歳の分布', level: 2 },
  { id: 'age-12-16', label: '現12-16歳の分布（小地域）', level: 2 },
  { id: 'mesh', label: '現高校生の分布（メッシュ）', level: 2 },
  { id: 'motivation', label: 'モチベーション', level: 2 },
  { id: 'future', label: '発展', level: 2 },
  { id: 'code', label: 'コード', level: 2 },
];

const CODE_HOTSPOT = `map6<-map5 %>%
  mutate(hotspot=if_else(exp2>=5.8,1,0)) %>%
  filter(hotspot==1) %>%
  mutate(exp1=round(exp1,digits = 1),
         exp2=round(exp2,digits = 1)) %>%
  select(geometry,exp1,exp2,S_NAME,JINKO,SETAI,hotspot) %>%
  rename(中学生推定人数=exp1,
         高校生_浪人推定人数=exp2,
         町名=S_NAME,
         単位区人口=JINKO,
         世帯数=SETAI) %>%
  filter(!町名=="長浜")
sfa<-intersec %>%
  select(geometry,total) %>%
  mutate(hot=if_else(total>=27,1,0)) %>%
  filter(hot==1) %>%
  rename(合計人数=total)

mp<-mapview::mapview(sfa,
                     zcol="hot",
                     col.regions = c("orange"),
                     map.types =c("Esri.WorldImagery","OpenStreetMap"))

mapview::mapview(x=map6,
                 zcol="hotspot",
                 col.regions = "red",
                 color="transparent",
                 map.types =c("OpenStreetMap","Esri.WorldImagery"))+
  (mp)`;

const CODE_FULL = `isogo<-sf::read_sf(dsn="data/hama/r2kb14107.shp")
kanazawa<-sf::read_sf(dsn="data/hama/r2kb14108.shp")
mesh1<-sf::read_sf(dsn="data/hamamesh/MESH05238.shp")
mesh2<- sf::read_sf(dsn="data/hamamesh/MESH05239.shp")
mesh3<-sf::read_sf(dsn="data/hamamesh/MESH05338.shp")
mesh4<-sf::read_sf(dsn="data/hamamesh/MESH05339.shp")

layer <- read_csv("data/hama/layer.csv",
                  locale = locale(encoding = "SHIFT-JIS"))

layer2<-layer %>%
  filter(CITYNAME == "横浜市磯子区"|CITYNAME=="横浜市金沢区") %>%
  mutate(jinko=as.numeric(T001082001),
         juku1=as.numeric(juku1),
         juku2=as.numeric(juku2),
         juku1m=as.numeric(juku1m),
         juku2m=as.numeric(juku2m),
         juku1w=as.numeric(juku1w),
         juku2w=as.numeric(juku2w)) %>%
  select(KEY_CODE ,CITYNAME,NAME,jinko,juku1,juku2,juku1m,juku2m,juku1w,juku2w) %>%
  mutate(per1=juku1/jinko,
         per2=juku2/jinko)

area<-bind_rows(isogo,kanazawa)
area2<-area %>%
  mutate(persetai=JINKO/SETAI) %>%
  select(KEY_CODE,CITY_NAME,S_NAME,AREA,JINKO,SETAI,geometry,PERIMETER)

area3<-left_join(area2,layer2,by=c("S_NAME"="NAME"))
area4 <- area3 %>%
  mutate(exp1=JINKO*per1,
         exp2=JINKO*per2) %>%
  mutate(scale1=scale(exp1),
         kiken=JINKO/(SETAI+1),
         lnkiken=log(kiken+1))

area5 <- area4 %>%
  mutate(real=if_else(lnkiken>=2,0,as.numeric(JINKO))) %>%
  select(KEY_CODE.x,real,S_NAME) %>%
  as.tibble()

area6<-area5 %>%
  select(S_NAME,real) %>%
  group_by(S_NAME) %>%
  summarise(pop=sum(real,na.rm=T))

m<-left_join(area4,area6,by="S_NAME") %>%
  mutate(k=pop-jinko) %>%
  mutate(p=if_else(lnkiken>=2,0,as.numeric(JINKO)),
         per1=if_else(k<=500 & k>=-500,juku1/pop,juku1/jinko),
         per2=if_else(k<=500 & k>=-500,juku2/pop,juku2/jinko),
         exp1=p*per1,
         exp2=p*per2)

# Mesh data
mesh<-bind_rows(mesh2,mesh4) %>%
  select(KEY_CODE,geometry) %>%
  mutate(KEY_CODE=as.numeric(KEY_CODE))
commute<-bind_rows(uppercom,lowercom)
commute2<-commute %>%
  select(KEY_CODE,T001109040,T001109041,T001109042) %>%
  mutate(total=as.numeric(T001109040),
         male=as.numeric(T001109041),
         female=as.numeric(T001109042))

hamamesh<-left_join(mesh,commute2,by="KEY_CODE")
hamamesh2<-na.omit(hamamesh)
hamacent<-sf::st_centroid(x=hamamesh2)
areaz<-sf::st_transform(area,crs=sf::st_crs(32654))
hamacent<-sf::st_transform(hamacent,crs=sf::st_crs(32654))
intersec<-sf::st_intersection(x=hamacent,y=areaz)
hamamesh3<-hamamesh %>% filter(KEY_CODE%in%intersec$KEY_CODE)`;

export function ChildExpPage() {
  const [hotspot, setHotspot] = useState<HotspotData | null>(null);
  const [map5, setMap5] = useState<CombinedMap5Data | null>(null);
  const [mesh, setMesh] = useState<MeshData | null>(null);
  const [loadErrors, setLoadErrors] = useState<Record<string, string>>({});

  useEffect(() => {
    let active = true;
    const load = <T,>(key: string, path: string, onSuccess: (data: T) => void) => {
      fetch(resolveRelativeUrl(path))
        .then(res => {
          if (!res.ok) throw new Error('HTTP ' + res.status);
          return res.json() as Promise<T>;
        })
        .then(data => { if (active) onSuccess(data); })
        .catch(() => {
          if (active) setLoadErrors(prev => ({ ...prev, [key]: '地図データの読み込みに失敗しました。' }));
        });
    };
    load<HotspotData>('hotspot', './data/reports/childexp-hotspot.json', setHotspot);
    load<CombinedMap5Data>('map5', './data/reports/childexp-map5.json', setMap5);
    load<MeshData>('mesh', './data/reports/childexp-mesh.json', setMesh);
    return () => { active = false; };
  }, []);

  const exp2Features = useMemo<MapPolygonFeature[]>(
    () =>
      map5
        ? map5.features.map(f => ({
            rings: f.rings,
            fillColor: f.fillExp2,
            fillOpacity: 0.65,
            color: '#FFFFFF',
            weight: 0.4,
            opacity: 0.6,
            label: f.labelExp2,
            props: f.props,
          }))
        : [],
    [map5]
  );

  const exp1Features = useMemo<MapPolygonFeature[]>(
    () =>
      map5
        ? map5.features.map(f => ({
            rings: f.rings,
            fillColor: f.fillExp1,
            fillOpacity: 0.65,
            color: '#FFFFFF',
            weight: 0.4,
            opacity: 0.6,
            label: f.labelExp1,
            props: f.props,
          }))
        : [],
    [map5]
  );

  return (
    <ReportLayout
      currentHref="childexp.html"
      kicker="データ分析 / 地域統計・GIS"
      title="受験生分布 磯子&金沢"
      lead="国勢調査の小地域・基本単位区・メッシュデータを用いた潜在的受験生分布の可視化。重複ポリゴンを統合し Canvas 描画で軽量化しています。"
      toc={TOC}
    >
      <section id="hotspot" className="scroll-mt-20 space-y-4">
        <h2 className="border-b border-border-strong pb-2 text-2xl font-bold text-ink">ホットスポット</h2>
        <p className="text-sm">上位25%以上の密集地帯・ホットスポットです。</p>
        <ul className="list-disc space-y-1 pl-5 text-sm">
          <li>黄色の点：押すと点を中心とした250m半径の円の中に高校生の数が分かる</li>
          <li>赤い区画：高校生が多くいると思われる基本単位区画</li>
        </ul>
        <CodeBlock title="ホットスポット抽出コード" code={CODE_HOTSPOT} />

        {hotspot ? (
          <InteractiveMap
            title="ホットスポット（map6 + sfa）"
            bounds={hotspot.bounds}
            polygonLayers={[{ name: hotspot.polygonLayerName, features: hotspot.polygons }]}
            pointLayers={[{ name: hotspot.pointLayerName, features: hotspot.points }]}
            legends={hotspot.legends}
            height={480}
          />
        ) : (
          <div className="rounded-xl border border-border bg-surface p-8 text-center text-sm text-muted">
            {loadErrors.hotspot || 'ホットスポット地図を読み込んでいます…'}
          </div>
        )}

        <p className="text-sm">
          黄色の点と赤い区画が重なっているようなエリアは特に確実性があります。金沢文庫、八景は特定の集合住宅に受験生が集中しており、杉田以北では住宅街にも万遍なく受験生が点在しています。
        </p>
      </section>

      <section id="age-17-20" className="scroll-mt-20 space-y-4">
        <h2 className="border-b border-border-strong pb-2 text-2xl font-bold text-ink">現17-20歳の分布</h2>
        {map5 ? (
          <InteractiveMap
            title="map5 - exp2（現17-20歳推定分布）"
            bounds={map5.bounds}
            polygonLayers={[{ name: 'map5 - exp2', features: exp2Features }]}
            legends={[map5.legendExp2]}
            height={480}
          />
        ) : (
          <div className="rounded-xl border border-border bg-surface p-8 text-center text-sm text-muted">
            {loadErrors.map5 || '分布地図を読み込んでいます…'}
          </div>
        )}
      </section>

      <section id="age-12-16" className="scroll-mt-20 space-y-4">
        <h2 className="border-b border-border-strong pb-2 text-2xl font-bold text-ink">現12-16歳の分布(小地域)</h2>
        {map5 ? (
          <InteractiveMap
            title="map5 - exp1（現12-16歳推定分布）"
            bounds={map5.bounds}
            polygonLayers={[{ name: 'map5 - exp1', features: exp1Features }]}
            legends={[map5.legendExp1]}
            height={480}
          />
        ) : (
          <div className="rounded-xl border border-border bg-surface p-8 text-center text-sm text-muted">
            {loadErrors.map5 || '分布地図を読み込んでいます…'}
          </div>
        )}
      </section>

      <section id="mesh" className="scroll-mt-20 space-y-4">
        <h2 className="border-b border-border-strong pb-2 text-2xl font-bold text-ink">現高校生の分布（メッシュ）</h2>
        {mesh ? (
          <InteractiveMap
            title={mesh.layerName}
            bounds={mesh.bounds}
            polygonLayers={[{ name: mesh.layerName, features: mesh.features }]}
            legends={mesh.legends}
            height={480}
          />
        ) : (
          <div className="rounded-xl border border-border bg-surface p-8 text-center text-sm text-muted">
            {loadErrors.mesh || 'メッシュ地図を読み込んでいます…'}
          </div>
        )}
      </section>

      <section id="motivation" className="scroll-mt-20 space-y-3">
        <h2 className="border-b border-border-strong pb-2 text-2xl font-bold text-ink">モチベーション</h2>
        <ul className="list-disc space-y-1.5 pl-5 text-sm">
          <li>総務省統計局から基礎地区データの開示</li>
          <li>基本単位区データは、国勢調査結果の集計上の最小地域単位で、街区もしくは街区に準じた小地域からなるデータです。小地域ごとに、人口総数、男女別世帯数、世帯総数が収録されています。（総務省）</li>
          <li>また、一つ大きいレイヤーのデータの小地域単位データ（〇〇区XX町△△丁目までのデータ）で層別の人口が分かる</li>
          <li><strong>やりたいこと：小地域単位データの15-19歳人口数を基本単位区の人口に勾配し、地域の潜在的な受験生人数を把握する</strong></li>
          <li>基本単位区データは老人ホームや療養所等も人口として捉えてしまう</li>
          <li>そこで、世帯数と人口と面積の関係で異常な値を除外した</li>
        </ul>
      </section>

      <section id="future" className="scroll-mt-20 space-y-3">
        <h2 className="border-b border-border-strong pb-2 text-2xl font-bold text-ink">発展</h2>
        <ul className="list-disc space-y-1.5 pl-5 text-sm">
          <li>中区や港南区にも適応、巡回セールスマン問題によって実際のポスティング最適化</li>
        </ul>
      </section>

      <section id="code" className="scroll-mt-20 space-y-3">
        <h2 className="border-b border-border-strong pb-2 text-2xl font-bold text-ink">コード</h2>
        <CodeBlock title="前処理・空間結合の R コード" code={CODE_FULL} />
      </section>
    </ReportLayout>
  );
}
