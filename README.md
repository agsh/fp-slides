# Build
Install http://nodejs.org
```
git clone https://github.com/agsh/fp-slides.git
cd fp-slides
npm install
npm start
firefox ./lections/index.html
```

Gulp generates `lections/index.html` with relative links to the built lecture HTML files.

# Docker

Build the slides with Node.js 19 and serve them with nginx:

```sh
docker run --rm -it -p 8080:80 $(docker build -q .)
```
Open http://localhost:8080 to see the lecture index.

