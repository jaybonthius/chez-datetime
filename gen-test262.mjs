// Writes tests/test262/calls.scm: every call to a Temporal constructor,
// method or getter that test262's tests for Temporal make, those of
// built-ins and of intl402, with the
// arguments and the result the reference polyfill gives, as data a Scheme
// reader reads. The polyfill passes test262, so its results are the ones
// the tests assert.
//
// ICU_TIMEZONE_FILES_DIR=ICU-TZ node gen-test262.mjs POLYFILL-LIB TEST262 OUT
//   ICU-TZ: tzdata/icunew/RELEASE/44/le of https://github.com/unicode-org/icu-data,
//     for the tz release of tests/tz, so that the polyfill's zones agree
//   POLYFILL-LIB: polyfill/lib of https://github.com/tc39/proposal-temporal
//   TEST262: a checkout of https://github.com/tc39/test262
//
// A call whose arguments are not plain data (functions, getters, symbols,
// Temporal.PlainYearMonth and PlainMonthDay, calendars other than ISO
// 8601), or beyond an intl402 test file's first 300, is counted, by
// reason, in the file's first datum rather than written. The second datum
// lists the methods; each call names its method by its index there.

import fs from 'node:fs';
import path from 'node:path';
import vm from 'node:vm';

const [polyfill, test262, out] = process.argv.slice(2);
console.log(`zone data: tz ${process.versions.tz}`);
const originalWarn = console.warn;
console.warn = () => {};
const Temporal = await import(path.resolve(polyfill, 'temporal.mjs'));
console.warn = originalWarn;

const roots = ['test/built-ins/Temporal', 'test/intl402/Temporal'].map((r) => path.join(test262, r));

class Unsupported extends Error {}

let depth = 0;
const records = new Map();
const perFile = new Map();

// A few of intl402's tests loop over every zone or every pair of zones;
// their first 300 distinct calls stand for the rest.
const perFileLimit = 300;
const unsupported = new Map();
let currentFile = '';

function tag(value) {
  return Object.prototype.toString.call(value);
}

function quote(s) {
  let r = '"';
  for (const ch of s) {
    const c = ch.codePointAt(0);
    if (ch === '"' || ch === '\\') r += '\\' + ch;
    else if (c < 32 || c > 126) r += '\\x' + c.toString(16) + ';';
    else r += ch;
  }
  return r + '"';
}

function number(v) {
  if (Number.isNaN(v)) return 'NaN';
  if (v === Infinity) return 'Infinity';
  if (v === -Infinity) return '-Infinity';
  if (Object.is(v, -0)) return '-0';
  if (Number.isInteger(v)) return BigInt(v).toString();
  return String(v);
}

function ser(v) {
  depth++;
  try {
    switch (typeof v) {
      case 'undefined': return 'undefined';
      case 'boolean': return v ? '#t' : '#f';
      case 'number': return Number.isInteger(v) && !Object.is(v, -0) ? number(v) : `(float ${quote(number(v))})`;
      case 'bigint': return `(bigint ${v.toString()})`;
      case 'string': return quote(v);
      case 'symbol': throw new Unsupported('a symbol');
      case 'function': throw new Unsupported('a function');
    }
    if (v === null) return 'null';
    const t = tag(v);
    const iso = (x) => {
      if (x.calendarId !== 'iso8601') throw new Unsupported('a calendar other than ISO 8601');
    };
    switch (t) {
      case '[object Temporal.PlainDate]': iso(v); return `(plain-date ${quote(v.toString())})`;
      case '[object Temporal.PlainTime]': return `(plain-time ${quote(v.toString())})`;
      case '[object Temporal.PlainDateTime]': iso(v); return `(plain-date-time ${quote(v.toString())})`;
      case '[object Temporal.Instant]': return `(instant ${v.epochNanoseconds.toString()})`;
      case '[object Temporal.ZonedDateTime]':
        iso(v);
        return `(zoned-date-time ${v.epochNanoseconds.toString()} ${quote(v.timeZoneId)})`;
      case '[object Temporal.Duration]':
        return `(span ${['years', 'months', 'weeks', 'days', 'hours', 'minutes', 'seconds', 'milliseconds',
          'microseconds', 'nanoseconds'].map((k) => BigInt(v[k]).toString()).join(' ')})`;
      case '[object Temporal.PlainYearMonth]': throw new Unsupported('Temporal.PlainYearMonth');
      case '[object Temporal.PlainMonthDay]': throw new Unsupported('Temporal.PlainMonthDay');
    }
    const proto = Object.getPrototypeOf(v);
    const plain = proto === null ||
      (Object.getPrototypeOf(proto) === null && Object.getOwnPropertyDescriptor(proto, 'constructor')?.value?.name === 'Object');
    if (!plain || Array.isArray(v)) throw new Unsupported('an object other than a plain one');
    const fields = [];
    for (const key of Reflect.ownKeys(v)) {
      if (typeof key !== 'string') throw new Unsupported('a symbol');
      const d = Object.getOwnPropertyDescriptor(v, key);
      if (!('value' in d)) throw new Unsupported('a getter');
      fields.push(`(${quote(key)} . ${ser(d.value)})`);
    }
    return `(bag ${fields.join(' ')})`;
  } finally {
    depth--;
  }
}

// Getters that read a field back add nothing to the call that made the
// value, whose result holds every field.
const fieldGetters = new Set([
  'Duration.get years', 'Duration.get months', 'Duration.get weeks', 'Duration.get days', 'Duration.get hours',
  'Duration.get minutes', 'Duration.get seconds', 'Duration.get milliseconds', 'Duration.get microseconds',
  'Duration.get nanoseconds', 'Instant.get epochNanoseconds', 'Instant.get epochMilliseconds',
  ...['PlainDate', 'PlainDateTime'].flatMap((t) =>
    ['year', 'month', 'monthCode', 'day', 'calendarId', 'era', 'eraYear'].map((f) => `${t}.get ${f}`)),
  ...['PlainTime', 'PlainDateTime'].flatMap((t) =>
    ['hour', 'minute', 'second', 'millisecond', 'microsecond', 'nanosecond'].map((f) => `${t}.get ${f}`))
]);

const methods = [];
const methodIndexes = new Map();
function methodIndex(name) {
  if (!methodIndexes.has(name)) {
    methodIndexes.set(name, methods.length);
    methods.push(name);
  }
  return methodIndexes.get(name);
}

function record(name, receiver, args, call) {
  if (depth > 0 || fieldGetters.has(name)) return call();
  let head;
  try {
    head = `${methodIndex(name)} ${receiver === undefined ? 'none' : ser(receiver)} (${args.map(ser).join(' ')})`;
  } catch (e) {
    if (!(e instanceof Unsupported)) throw e;
    unsupported.set(e.message, (unsupported.get(e.message) ?? 0) + 1);
    return call();
  }
  depth++;
  let result, threw;
  try {
    result = call();
  } catch (e) {
    threw = e;
  } finally {
    depth--;
  }
  let tail;
  try {
    tail = threw ? `(throws ${quote(threw?.name ?? 'Error')})` : ser(result);
  } catch (e) {
    if (!(e instanceof Unsupported)) throw e;
    unsupported.set(e.message, (unsupported.get(e.message) ?? 0) + 1);
    tail = null;
  }
  if (tail) {
    const line = `(${head} ${tail})`;
    if (!records.has(line)) {
      const n = perFile.get(currentFile) ?? 0;
      if (n < perFileLimit || !currentFile.includes('intl402')) {
        records.set(line, currentFile);
        perFile.set(currentFile, n + 1);
      } else {
        unsupported.set('beyond a file\'s first 300 calls', (unsupported.get('beyond a file\'s first 300 calls') ?? 0) + 1);
      }
    }
  }
  if (threw) throw threw;
  return result;
}

const types = ['Duration', 'Instant', 'PlainDate', 'PlainDateTime', 'PlainTime', 'ZonedDateTime'];
const wrapped = {};
for (const type of types) {
  const C = Temporal[type];
  const proto = C.prototype;
  for (const key of Object.getOwnPropertyNames(proto)) {
    if (key === 'constructor') continue;
    const d = Object.getOwnPropertyDescriptor(proto, key);
    if (d.get) {
      const get = d.get;
      Object.defineProperty(proto, key, { ...d, get() { return record(`${type}.get ${key}`, this, [], () => get.call(this)); } });
    } else if (typeof d.value === 'function') {
      const f = d.value;
      Object.defineProperty(proto, key, {
        ...d,
        value: { [key](...args) { return record(`${type}.prototype.${key}`, this, args, () => f.apply(this, args)); } }[key]
      });
    }
  }
  const statics = {};
  for (const key of Object.getOwnPropertyNames(C)) {
    const d = Object.getOwnPropertyDescriptor(C, key);
    if (typeof d.value === 'function') statics[key] = d.value;
  }
  wrapped[type] = new Proxy(C, {
    construct(target, args, newTarget) {
      if (newTarget !== wrapped[type]) return Reflect.construct(target, args, newTarget);
      return record(`${type}.new`, undefined, args, () => Reflect.construct(target, args));
    },
    get(target, key, receiver) {
      if (typeof key === 'string' && Object.hasOwn(statics, key)) {
        const f = statics[key];
        return { [key](...args) { return record(`${type}.${key}`, undefined, args, () => f.apply(target, args)); } }[key];
      }
      return Reflect.get(target, key, target);
    }
  });
}
const TemporalNamespace = Object.create(Object.getPrototypeOf(Temporal));
for (const key of Object.keys(Temporal)) TemporalNamespace[key] = wrapped[key] ?? Temporal[key];

// Tests replace methods and getters of the shared prototypes to observe
// calls; each test starts from the descriptors as wrapped.
const saved = [];
for (const type of types) {
  for (const target of [Temporal[type], Temporal[type].prototype]) {
    saved.push([target, Object.fromEntries(Reflect.ownKeys(target).map((k) => [k, Object.getOwnPropertyDescriptor(target, k)]))]);
  }
}
function restore() {
  for (const [target, descriptors] of saved) {
    for (const key of Reflect.ownKeys(target)) {
      if (!(key in descriptors)) { try { delete target[key]; } catch {} }
    }
    for (const key of Reflect.ownKeys(descriptors)) {
      const d = Object.getOwnPropertyDescriptor(target, key);
      const want = descriptors[key];
      if (!d || d.value !== want.value || d.get !== want.get || d.set !== want.set) {
        try { Object.defineProperty(target, key, want); } catch {}
      }
    }
  }
}

const harnessCache = new Map();
function harness(name) {
  if (!harnessCache.has(name)) harnessCache.set(name, fs.readFileSync(path.join(test262, 'harness', name), 'utf8'));
  return harnessCache.get(name);
}

function frontmatter(source) {
  const m = source.match(/\/\*---([\s\S]*?)---\*\//);
  const text = m ? m[1] : '';
  const includes = (text.match(/includes:\s*\[([^\]]*)\]/)?.[1] ?? '')
    .split(',').map((s) => s.trim()).filter(Boolean);
  const flags = (text.match(/flags:\s*\[([^\]]*)\]/)?.[1] ?? '').split(',').map((s) => s.trim());
  const negative = /negative:/.test(text);
  return { includes, flags, negative };
}

function* walk(dir) {
  for (const entry of fs.readdirSync(dir, { withFileTypes: true }).sort((a, b) => (a.name < b.name ? -1 : 1))) {
    const p = path.join(dir, entry.name);
    if (entry.isDirectory()) yield* walk(p);
    else if (entry.name.endsWith('.js')) yield p;
  }
}

let files = 0;
let failed = 0;
for (const file of roots.flatMap((root) => [...walk(root)])) {
  const source = fs.readFileSync(file, 'utf8');
  const { includes, flags, negative } = frontmatter(source);
  if (negative || flags.includes('async') || file.includes(`${path.sep}Now${path.sep}`)) continue;
  currentFile = path.relative(test262, file);
  const scripts = ['assert.js', 'sta.js', 'compareArray.js', 'propertyHelper.js', ...includes];
  const context = vm.createContext({
    Temporal: Object.assign(Object.create(Object.getPrototypeOf(Temporal)), TemporalNamespace),
    $262: { createRealm() { throw new Error('no other realms'); } },
    console, BigInt, Error, RangeError, TypeError, SyntaxError
  });
  try {
    for (const h of scripts) vm.runInContext(harness(h), context, { filename: h });
    vm.runInContext((flags.includes('onlyStrict') ? '"use strict";\n' : '') + source, context, { filename: file });
  } catch (e) {
    failed++;
    if (process.env.SHOW_FAILURES) console.log(currentFile, String(e).slice(0, 300));
  }
  restore();
  files++;
}

const lines = [...records.keys()];
const reasons = [...unsupported.entries()].sort().map(([k, v]) => `(${quote(k)} . ${v})`).join(' ');
fs.writeFileSync(out,
  `(${files} ${failed} (${reasons}))\n(${methods.map(quote).join(' ')})\n` + lines.join('\n') + '\n');
console.log(`${files} files (${failed} raised under the recorder), ${lines.length} calls, unsupported: ${reasons}`);
