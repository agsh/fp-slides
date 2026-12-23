FROM node:19 AS build

WORKDIR /app
COPY package*.json ./
RUN npm install
COPY . .
RUN npm start

FROM nginx:alpine

COPY nginx.conf /etc/nginx/conf.d/default.conf
COPY --from=build /app/lections/ /www-data/

EXPOSE 80
