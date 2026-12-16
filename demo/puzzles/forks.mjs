const key = 'sheetlang:forks:1';
export function copies() {
  try {
    return JSON.parse(localStorage.getItem(key)) ?? [];
  } catch {
    return [];
  }
}
export function saveCopy(fork) {
  const list = copies().filter((x) => x.name !== fork.name);
  localStorage.setItem(key, JSON.stringify([...list, fork]));
}
export function duplicate(base, original) {
  const used = new Set(copies().map((x) => x.name));
  let name = base + '_copy';
  for (let i = 2; used.has(name); i++) name = base + '_copy' + i;
  const fork = { base, name, cells: { ...original?.cells } };
  saveCopy(fork);
  return fork;
}
