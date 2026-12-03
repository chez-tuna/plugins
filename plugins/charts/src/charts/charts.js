import { rocket } from "datastar";
import { dragThreshold } from "views";

// Every module in web:scripts loads with every page, and ECharts is over
// a megabyte, so it loads when the first chart is drawn.
let library = null;

function loadECharts() {
  library ??= import("./vendor/echarts.esm.min.js");
  return library;
}

const iec = ["B", "KiB", "MiB", "GiB", "TiB", "PiB", "EiB"];

function plain(v) {
  if (Number.isInteger(v)) return String(v);
  return v.toFixed(Math.abs(v) < 10 ? 2 : 1);
}

function bytes(v) {
  let x = Math.abs(v);
  let i = 0;
  while (x >= 1024 && i < iec.length - 1) {
    x /= 1024;
    i += 1;
  }
  return `${Math.sign(v) < 0 ? "-" : ""}${i === 0 ? x : x.toFixed(1)} ${iec[i]}`;
}

const units = {
  ratio: (v) => `${(v * 100).toFixed(1)} %`,
  bytes,
  "bytes-per-second": (v) => `${bytes(v)}/s`,
  hertz: (v) => (Math.abs(v) >= 1e9 ? `${(v / 1e9).toFixed(2)} GHz` : `${Math.round(v / 1e6)} MHz`),
  celsius: (v) => `${plain(v)} °C`,
  watts: (v) => `${plain(v)} W`,
  volts: (v) => `${plain(v)} V`,
  amperes: (v) => `${plain(v)} A`,
  rpm: (v) => `${Math.round(v)} rpm`,
  seconds: (v) => `${plain(v)} s`,
};

function formatter(unit) {
  if (unit === null) return plain;
  return units[unit] ?? ((v) => `${plain(v)} ${unit}`);
}

const binary = new Set(["bytes", "bytes-per-second"]);

function whole(x) {
  return Number.isInteger(x) || Math.abs(x) >= 10 ? x.toFixed(0) : x.toFixed(1);
}

// An axis names its two ends, which niceEnd keeps round, so its labels
// take no decimals a round number does not need.
function axisFormatter(unit) {
  if (unit === "ratio") return (v) => `${Math.round(v * 100)} %`;
  if (binary.has(unit)) {
    return (v) => {
      let x = Math.abs(v);
      let i = 0;
      while (x >= 1024 && i < iec.length - 1) {
        x /= 1024;
        i += 1;
      }
      return `${Math.sign(v) < 0 ? "-" : ""}${whole(x)} ${iec[i]}${unit === "bytes" ? "" : "/s"}`;
    };
  }
  const format = formatter(unit);
  return (v) => format(Number(whole(v)));
}

const steps = [1, 1.2, 1.5, 2, 2.5, 3, 4, 5, 6, 8, 10];

function niceEnd(v, unit) {
  if (!(v > 0)) return 1;
  const base = binary.has(unit) ? 1024 ** Math.floor(Math.log(v) / Math.log(1024)) : 1;
  const x = v / base;
  const power = 10 ** Math.floor(Math.log10(x));
  return steps.find((s) => s * power >= x) * power * base;
}

function valueExtent(chart) {
  let low = 0;
  let high = 0;
  if (chart.kind === "stacked-area") {
    const sums = new Map();
    for (const series of chart.series) for (const [time, value] of series.points) sums.set(time, (sums.get(time) ?? 0) + value);
    for (const sum of sums.values()) high = Math.max(high, sum);
  } else {
    for (const series of chart.series) {
      for (const [, value] of series.points) {
        high = Math.max(high, value);
        low = Math.min(low, value);
      }
    }
  }
  for (const limit of chart.limits) high = Math.max(high, limit.value);
  return [low, high];
}

// A break is where readings of the series stopped, so a null there keeps
// ECharts from joining the points on either side.
function seriesData(series) {
  const data = [];
  let b = 0;
  for (const [time, value] of series.points) {
    while (b < series.breaks.length && series.breaks[b] < time) data.push([series.breaks[b++] * 1000, null]);
    data.push([time * 1000, value]);
  }
  return data;
}

// A custom property's computed value is the text it was given, not a
// colour, so a probe element resolves each token as the page draws it.
// The tokens compute to oklch(), which ECharts' colour parser does not
// read, so a highlight it lifts from such a colour paints nothing; a
// pixel filled with the colour gives it in sRGB, as rgb() or rgba().
function tokenReader(host) {
  const probe = document.createElement("span");
  probe.hidden = true;
  host.append(probe);
  const pixel = document.createElement("canvas").getContext("2d", { willReadFrequently: true });
  pixel.canvas.width = 1;
  pixel.canvas.height = 1;
  return (name, fallback) => {
    probe.style.color = fallback === undefined ? `var(${name})` : `var(${name}, var(${fallback}))`;
    pixel.clearRect(0, 0, 1, 1);
    pixel.fillStyle = getComputedStyle(probe).color;
    pixel.fillRect(0, 0, 1, 1);
    const [r, g, b, a] = pixel.getImageData(0, 0, 1, 1).data;
    return a === 255 ? `rgb(${r}, ${g}, ${b})` : `rgba(${r}, ${g}, ${b}, ${(a / 255).toFixed(3)})`;
  };
}

// No series takes a hue near the warning token's, which a limit is drawn
// in; charts.css gives the keys' swatches the same colours.
const hues = ["blue", "pink", "green", "violet", "cyan", "teal", "indigo", "purple"];

// Forced colours draw every series in one colour, so each takes a dash.
const forced = matchMedia("(forced-colors: active)");
const dashes = ["solid", "dashed", "dotted", [8, 3, 2, 3]];

function paletteOf(read) {
  return {
    text: read("--charts-axis-text", "--tuna-text-muted"),
    strong: read("--tuna-text"),
    grid: read("--charts-grid-color", "--tuna-border"),
    limit: read("--charts-limit-color", "--tuna-warning"),
    surface: read("--tuna-surface-raised"),
    series: hues.map((hue, i) => read(`--charts-series-${i}-color`, `--tuna-${hue}-9`)),
  };
}

// The panel around a chart names it and its series, so the canvas draws
// no title or legend, which would lie over the plot; the value axis names
// only its two ends, and the grid's margins hold half of each label.
function optionOf(chart, palette, font) {
  const format = formatter(chart.unit);
  const text = { color: palette.text, fontFamily: font.family, fontSize: font.size };
  const limits = chart.limits.map((limit) => ({ yAxis: limit.value, name: limit.label }));
  const [low, high] = valueExtent(chart);
  const min = chart.range?.min ?? (low < 0 ? -niceEnd(-low, chart.unit) : 0);
  const max = chart.range?.max ?? niceEnd(high, chart.unit);
  const axisText = axisFormatter(chart.unit);
  const margin = Math.ceil(font.size * 0.75) + 2;
  return {
    animation: false,
    aria: { enabled: true },
    color: palette.series,
    textStyle: text,
    grid: { left: 4, right: 6, top: margin, bottom: margin, containLabel: true },
    tooltip: {
      trigger: "axis",
      valueFormatter: (v) => (v === null || v === undefined ? "–" : format(v)),
      backgroundColor: palette.surface,
      borderColor: palette.grid,
      textStyle: { ...text, color: palette.strong },
    },
    xAxis: {
      type: "time",
      min: chart.start === null ? undefined : chart.start * 1000,
      max: chart.end === null ? undefined : chart.end * 1000,
      axisLabel: { show: false },
      axisTick: { show: false },
      axisLine: { lineStyle: { color: palette.grid } },
      splitLine: { show: false },
    },
    yAxis: {
      type: "value",
      min,
      max,
      interval: max - min,
      axisLabel: { ...text, showMinLabel: true, showMaxLabel: true, formatter: (v) => (v === 0 ? "0" : axisText(v)) },
      splitLine: { lineStyle: { color: palette.grid } },
    },
    series: chart.series.map((series, i) => ({
      type: "line",
      name: series.name,
      data: seriesData(series),
      showSymbol: false,
      connectNulls: false,
      ...(forced.matches ? { lineStyle: { type: dashes[i % dashes.length] } } : {}),
      ...(chart.kind === "line" ? {} : { areaStyle: { opacity: 0.3 } }),
      ...(chart.kind === "stacked-area" ? { stack: "all" } : {}),
      ...(i === 0 && limits.length > 0
        ? {
            markLine: {
              silent: true,
              symbol: "none",
              data: limits,
              lineStyle: { color: palette.limit, type: "solid", width: 1.5 },
              label: { formatter: "{b}", position: "insideEndTop", color: palette.limit, fontFamily: font.family, fontSize: font.size },
            },
          }
        : {}),
    })),
  };
}

function nearestSeries(instance, chart, time, y) {
  let best = null;
  let distance = Infinity;
  chart.series.forEach((series, i) => {
    let near = null;
    for (const point of series.points) {
      if (near === null || Math.abs(point[0] * 1000 - time) < Math.abs(near[0] * 1000 - time)) near = point;
    }
    if (near === null) return;
    const [, py] = instance.convertToPixel({ seriesIndex: i }, [near[0] * 1000, near[1]]);
    if (Math.abs(py - y) < distance) {
      distance = Math.abs(py - y);
      best = i;
    }
  });
  return best;
}

rocket("charts-chart", {
  mode: "light",
  ignoredByMorph: "children",
  renderOnPropChange: false,
  props: ({ json, string }) => ({
    chart: json.default(() => ({ series: [], limits: [] })),
    connect: string.default(""),
  }),
  render: ({ html }) =>
    html`<div class="charts-canvas"></div><div class="charts-band" hidden></div><div class="charts-empty" hidden>No data</div>`,
  onFirstRender: ({ host, props, observeProps, cleanup }) => {
    const canvas = host.querySelector(".charts-canvas");
    const band = host.querySelector(".charts-band");
    const empty = host.querySelector(".charts-empty");
    const read = tokenReader(host);
    let palette = paletteOf(read);
    let echarts = null;
    let instance = null;
    let disposed = false;

    const update = () => {
      const chart = props.chart;
      empty.hidden = chart.series.some((series) => series.points.length > 0);
      if (instance !== null) {
        const style = getComputedStyle(host);
        const font = { family: style.fontFamily, size: parseFloat(style.fontSize) };
        instance.setOption(optionOf(chart, palette, font), { replaceMerge: ["series"] });
      }
    };

    const connect = () => {
      instance.group = props.connect;
      echarts.connect(props.connect);
    };

    const recolour = () => {
      palette = paletteOf(read);
      update();
    };

    loadECharts().then((loaded) => {
      if (disposed) return;
      echarts = loaded;
      instance = echarts.init(canvas, null, { renderer: "canvas" });
      connect();
      update();
    });

    observeProps(update, "chart");
    observeProps(() => instance !== null && connect(), "connect");

    // Tokens follow the system's light or dark setting through
    // light-dark(), which tells no component.
    const scheme = matchMedia("(prefers-color-scheme: dark)");
    scheme.addEventListener("change", recolour);
    forced.addEventListener("change", recolour);

    // A theme or user.css changes tokens when its stylesheet has loaded,
    // which is after the screen that names it.
    const loaded = (event) => {
      if (event.target instanceof HTMLLinkElement) recolour();
    };
    document.addEventListener("load", loaded, true);

    let frame = 0;
    const resize = new ResizeObserver(() => {
      cancelAnimationFrame(frame);
      frame = requestAnimationFrame(() => {
        if (instance === null) return;
        instance.resize();
        update();
      });
    });
    resize.observe(canvas);

    host.addEventListener("tuna-part", (event) => {
      if (instance === null) return;
      const { x, y } = event.detail;
      const [time] = instance.convertFromPixel({ gridIndex: 0 }, [x, y]);
      if (!Number.isFinite(time)) return;
      event.detail.part = { time: time / 1000, series: nearestSeries(instance, props.chart, time, y) };
    });

    let pressed = null;
    host.addEventListener("mousedown", (event) => {
      if (event.button === 0) pressed = event.clientX;
    });
    const moved = (event) => {
      if (pressed === null) return;
      if ((event.buttons & 1) === 0) {
        released();
        return;
      }
      if (Math.abs(event.clientX - pressed) <= dragThreshold) return;
      const box = canvas.getBoundingClientRect();
      const from = Math.max(box.left, Math.min(pressed, event.clientX));
      const to = Math.min(box.right, Math.max(pressed, event.clientX));
      band.style.insetInlineStart = `${from - box.left}px`;
      band.style.inlineSize = `${Math.max(0, to - from)}px`;
      band.hidden = false;
    };
    const released = () => {
      pressed = null;
      band.hidden = true;
    };
    window.addEventListener("mousemove", moved, { passive: true });
    window.addEventListener("mouseup", released, true);

    cleanup(() => {
      disposed = true;
      cancelAnimationFrame(frame);
      resize.disconnect();
      scheme.removeEventListener("change", recolour);
      forced.removeEventListener("change", recolour);
      document.removeEventListener("load", loaded, true);
      window.removeEventListener("mousemove", moved);
      window.removeEventListener("mouseup", released, true);
      instance?.dispose();
    });
  },
});
