import {HourlyForecast} from './gui-actions.mjs';
import {decodeWeather, windComponents} from './weather-timeline.mjs';

const oceanStartupForecast = new URL('./assets/weather/ocean-noaa-gfs-20261224T1500Z.json', import.meta.url);

export function loadOceanStartupWeather(address, signal) {
  return loadStartupWeather(address, signal, oceanStartupForecast);
}

export async function loadStartupWeather(address, signal, fallback) {
  const file = address.searchParams.get('weatherFile');
  const mode = address.searchParams.get('weather');
  if (!file && (!fallback || mode === 'manual' || mode === 'live')) return;
  const source = file ? new URL(file, address) : fallback;
  if (source.origin !== address.origin) throw new Error('Preloaded weather must be served alongside the simulation.');
  const response = await fetch(source, {signal});
  if (!response.ok) throw new Error('Could not load pinned weather (HTTP ' + response.status + ').');
  return decodeWeather(await response.json());
}

const browserForecast = 'https://api.open-meteo.com/v1/gfs';
const variables = ['temperature_2m', 'rain', 'snowfall', 'wind_speed_10m', 'wind_direction_10m',
  'cloud_cover_low', 'cloud_cover_mid', 'cloud_cover_high'];

export async function fetchWeather(origin, signal, utc) {
  const service = document.querySelector('meta[name="rumoca-weather-endpoint"]')?.content || './weather/gfs';
  const endpoint = new URL(service, document.baseURI);
  endpoint.searchParams.set('latitude', origin.latitude);
  endpoint.searchParams.set('longitude', origin.longitude);
  if (utc !== undefined) endpoint.searchParams.set('utc', utc);
  try {
    const response = await fetch(endpoint, {signal});
    if (response.ok && response.headers.get('content-type')?.includes('application/json')) {
      return decodeWeather(await response.json());
    }
    if (response.status !== 404 && response.status !== 502 && response.status !== 503) {
      throw new Error('Weather service returned HTTP ' + response.status + '.');
    }
  } catch (error) {
    if (signal.aborted || utc !== undefined) throw error;
  }
  if (utc !== undefined) throw new Error('The forecast archive is unavailable. Load a pinned weather file for that time.');
  const url = new URL(browserForecast);
  url.search = new URLSearchParams({latitude: origin.latitude, longitude: origin.longitude, hourly: variables.join(','),
    wind_speed_unit: 'ms', timeformat: 'unixtime', forecast_hours: 24});
  const response = await fetch(url, {signal});
  if (!response.ok) throw new Error('GFS forecast returned HTTP ' + response.status + '.');
  const {hourly} = await response.json();
  const frames = hourly?.time?.flatMap((time, n) => {
    if (variables.some(name => !Number.isFinite(hourly[name]?.[n]))) return [];
    const sample = HourlyForecast({celsius:hourly.temperature_2m[n],snowDepth:hourly.snowfall[n],
      lowPercent:hourly.cloud_cover_low[n],middlePercent:hourly.cloud_cover_mid[n],highPercent:hourly.cloud_cover_high[n]});
    const wind = windComponents(hourly.wind_speed_10m[n], hourly.wind_direction_10m[n]);
    return [{utc:time, values:{...wind, ...sample, rain:hourly.rain[n]}}];
  });
  return decodeWeather({version: 1, source: 'NOAA GFS via Open-Meteo (local forecast)', frames});
}
