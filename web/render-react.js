import React from 'react';
import { createRoot } from 'react-dom/client';

// This bundle runs only in the opaque-origin renderer, never in the worksheet.
export function component(root, source, fail) {
	if (window.origin !== 'null' || window === window.parent) throw Error('Expected a sandboxed cell.');
	const render = new Function('React', 'h', 'value', '"use strict";\n' + source);
	function Cell({ value }) {
		return render(React, React.createElement, value);
	}
	const tree = createRoot(root, { onUncaughtError: fail });
	return (value) => tree.render(React.createElement(Cell, { value }));
}
