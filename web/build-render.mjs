// Bundle the same React as Studio, without requiring a dev server or a CDN at runtime.
import { build } from 'vite';
import { fileURLToPath } from 'node:url';
const here = (name) => fileURLToPath(new URL(name, import.meta.url));
await build({
	configFile: false,
	publicDir: false,
	define: { 'process.env.NODE_ENV': '"production"' },
	build: {
		emptyOutDir: false,
		outDir: here('../demo/pkg/'),
		lib: {
			entry: here('render-react.js'),
			formats: ['iife'],
			name: 'SheetReact',
			fileName: () => 'react.js',
		},
	},
});
