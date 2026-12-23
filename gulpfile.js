const gulp = require('gulp');
const pug = require('gulp-pug');
const reveal = require('gulp-revealjs');
const { readdir, writeFile } = require('node:fs/promises');

// Compile pug to reveal.js HTML
function compile() {
	return gulp.src('sources/*.pug')
		.pipe(pug({}))
		.pipe(reveal({ revealOptions: { mouseWheel: true } }))
		.pipe(gulp.dest('lections/'));
}

// Copy images
function images() {
	return gulp.src('sources/img/**')
		.pipe(gulp.dest('lections/img'));
}

// Generate an index of the built slides
async function index() {
	const files = (await readdir('lections', { withFileTypes: true }))
		.filter((entry) => entry.isFile() && entry.name.endsWith('.html') && entry.name !== 'index.html')
		.map((entry) => entry.name)
		.sort((a, b) => a.localeCompare(b, 'en', { numeric: true }));
	const escapeHtml = (text) => text.replaceAll('&', '&amp;').replaceAll('<', '&lt;').replaceAll('>', '&gt;');
	const links = files.map((file) => `<li><a href="./${encodeURIComponent(file)}">${escapeHtml(file)}</a></li>`).join('\n      ');

	await writeFile('lections/index.html', `<!doctype html>
<html lang="en">
  <head>
    <meta charset="utf-8">
    <meta name="viewport" content="width=device-width, initial-scale=1">
    <title>Functional Programming Lectures</title>
  </head>
  <body>
    <h1>Functional Programming Lectures</h1>
    <ul>
      ${links}
    </ul>
  </body>
</html>
`);
}

// Build the index after compiling slides, while copying images in parallel
exports.default = gulp.parallel(gulp.series(compile, index), images);

// Export individual tasks if needed
exports.compile = compile;
exports.images = images;
exports.index = index;
