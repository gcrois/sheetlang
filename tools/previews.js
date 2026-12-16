export default {
  fetch(request, env) {
    const url = new URL(request.url);
    const variants = routes[url.pathname];
    if (variants) {
      for (const [selector, path] of Object.entries(variants)) {
        const [key, value] = selector.split('=');
        if (url.searchParams.get(key) === value) {
          url.pathname = path;
          url.search = '';
          return env.ASSETS.fetch(new Request(url, request));
        }
      }
    }
    return env.ASSETS.fetch(request);
  },
};
