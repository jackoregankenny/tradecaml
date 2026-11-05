// Types for tradecaml.js. Loading the script defines the global `tradecaml`;
// under a bundler, `import tradecaml from "tradecaml"` gives the same object.

declare namespace tradecaml {
  type Theme = "dark" | "light";
  type Renderer = "webgpu" | "canvas";
  type Scale = "linear" | "log" | "percent" | "indexed";
  type Interval = "1m" | "5m" | "15m" | "30m" | "1H" | "4H" | "D" | "W";
  type Style =
    | "candles" | "hollow" | "volume-candles" | "heikin-ashi" | "bars" | "high-low" | "columns"
    | "line" | "line-markers" | "step-line" | "area" | "hlc-area" | "baseline" | "svp" | "tpo"
    | "footprint" | "heatmap" | "renko" | "line-break" | "kagi" | "point-figure";
  type Tool = "trend" | "ray" | "hline" | "vline" | "rect" | "fib";
  type Numbers = ArrayLike<number>;

  interface Common {
    setScale(scale: Scale): void;
    setTool(tool: Tool | null): void;
    setMagnet(on: boolean): void;
    getDrawings(): string;
    setDrawings(saved: string): void;
    onDrawingsChange(f: () => void): void;
    /** Bar indices on candle charts (bar i is at i), x values on line charts. */
    visibleRange(): [number, number];
    setVisibleRange(from: number, to: number): void;
    /** The crosshair at CSS px in the plot, as if the pointer were there. */
    setCrosshair(x: number, y: number): void;
    clearCrosshair(): void;
    setTheme(theme: Theme): void;
    fit(): void;
    destroy(): void;
  }

  interface Bars { time: Numbers; open: Numbers; high: Numbers; low: Numbers; close: Numbers; volume: Numbers }

  /** tradecaml's own feed shape (see `widget` for TradingView's). */
  interface Datafeed {
    history(symbol: string, interval: Interval, before: number, count: number, done: (bars: Bars) => void): void;
    subscribe(symbol: string, interval: Interval, onTrade: (time: number, price: number, volume: number) => void): () => void;
  }

  interface CandleChart extends Common {
    appendBar(time: number, open: number, high: number, low: number, close: number, volume: number): void;
    tick(price: number, volume: number): void;
    setData(bars: Bars): void;
    reset(): void;
    addIndicator(name: "sma" | "ema" | "bb" | "rsi" | "macd" | "vwap", params?: Record<string, number>): number;
    removeIndicator(id: number): void;
    setStyle(style: Style): void;
    setVolumeProfile(on: boolean): void;
    setSymbol(symbol: string): void;
    setInterval(interval: Interval): void;
    onFeedEvent(f: (event: "loading" | "loaded" | "prepended" | "live") => void): void;
  }

  interface LineChart extends Common {
    append(x: number, y: number): void;
    setLast(y: number): void;
    setData(x: Numbers, y: Numbers): void;
  }

  interface ChartOptions { theme?: Theme; renderer?: Renderer; name?: string }

  // ---- TradingView compatibility: the subset of the Charting Library's
  // datafeed and widget API that tradecaml implements. ----

  /** "1", "5", "15", "60", "240", "1D", "1W"... */
  type ResolutionString = string;

  interface TVBar { time: number; open: number; high: number; low: number; close: number; volume?: number }
  interface TVSymbolInfo { name: string; [key: string]: unknown }
  interface TVPeriodParams { from: number; to: number; countBack: number; firstDataRequest: boolean }

  interface TVDatafeed {
    onReady(callback: (configuration: object) => void): void;
    resolveSymbol(symbolName: string, onResolve: (info: TVSymbolInfo) => void, onError: (reason: string) => void): void;
    getBars(
      info: TVSymbolInfo, resolution: ResolutionString, periodParams: TVPeriodParams,
      onResult: (bars: TVBar[], meta: { noData?: boolean }) => void, onError: (reason: string) => void): void;
    subscribeBars(
      info: TVSymbolInfo, resolution: ResolutionString, onTick: (bar: TVBar) => void,
      listenerGuid: string, onResetCacheNeeded: () => void): void;
    unsubscribeBars(listenerGuid: string): void;
    searchSymbols?(userInput: string, exchange: string, symbolType: string, onResult: (items: object[]) => void): void;
  }

  interface Subscription<T extends unknown[]> {
    subscribe(context: object | null, callback: (...args: T) => void): void;
    unsubscribe(context: object | null, callback: (...args: T) => void): void;
    unsubscribeAll(context: object | null): void;
  }

  interface ChartApi {
    symbol(): string;
    resolution(): ResolutionString;
    setSymbol(symbol: string, callback?: () => void): void;
    setResolution(resolution: ResolutionString, callback?: () => void): void;
    /** TradingView's chart type numbers: 0 bars, 1 candles, 2 line, 3 area, 4 Renko, 5 Kagi,
        6 point & figure, 7 line break, 8 Heikin Ashi, 9 hollow candles, 10 baseline,
        12 high-low, 13 columns, 14 line with markers, 15 step line, 16 HLC area, 19 volume candles. */
    chartType(): number;
    setChartType(type: number): void;
    /** "Moving Average", "Moving Average Exponential", "Bollinger Bands", "Relative Strength Index",
        "MACD", "VWAP", "Volume", "Volume Profile Visible Range". Inputs as an array or an object. */
    createStudy(name: string, forceOverlay?: boolean, lock?: boolean, inputs?: unknown[] | Record<string, unknown>): Promise<number>;
    removeEntity(id: number): void;
    removeAllStudies(): void;
    getAllStudies(): { id: number; name: string }[];
    onSymbolChanged(): Subscription<[{ name: string }]>;
    onIntervalChanged(): Subscription<[ResolutionString]>;
    resetData(): void;
  }

  interface SavedLayout {
    symbol: string; interval: ResolutionString; chartType: number;
    studies: { name: string; inputs: unknown }[]; drawings: string;
  }

  interface WidgetOptions {
    container: HTMLElement | string;
    datafeed: TVDatafeed;
    symbol: string;
    interval: ResolutionString;
    theme?: "Dark" | "Light" | Theme;
    renderer?: Renderer;
  }

  interface Widget {
    onChartReady(callback: () => void): void;
    headerReady(): Promise<void>;
    activeChart(): ChartApi;
    chart(): ChartApi;
    setSymbol(symbol: string, interval: ResolutionString, callback?: () => void): void;
    changeTheme(theme: "Dark" | "Light" | Theme): Promise<void>;
    save(callback: (state: SavedLayout) => void): void;
    load(state: Partial<SavedLayout>): void;
    remove(): void;
    /** tradecaml's own API on the same chart: footprint, heatmap, drawings, scales... */
    tradecaml: CandleChart;
  }
}

declare const tradecaml: {
  version: string;
  candleChart(parent: HTMLElement, options: tradecaml.ChartOptions & (
    | tradecaml.Bars & { visibleBars?: number }
    | { datafeed: tradecaml.Datafeed; symbol: string; interval: tradecaml.Interval })): tradecaml.CandleChart;
  lineChart(parent: HTMLElement, options: tradecaml.ChartOptions & { x: tradecaml.Numbers; y: tradecaml.Numbers }): tradecaml.LineChart;
  syntheticFeed(): tradecaml.Datafeed;
  /** A drop-in for `new TradingView.widget(...)`. */
  widget: new (options: tradecaml.WidgetOptions) => tradecaml.Widget;
};

export default tradecaml;
export as namespace tradecaml;
