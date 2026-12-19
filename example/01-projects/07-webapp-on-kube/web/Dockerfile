FROM node:26.15.0-alpine3.25 AS build
WORKDIR /src
COPY package.json package-lock.json ./
RUN npm ci --no-audit --no-fund
COPY index.html vite.config.js ./
COPY src ./src
RUN npm run build

FROM nginx:1.30.9-alpine3.24
COPY nginx.conf /etc/nginx/nginx.conf
COPY --from=build /src/dist /usr/share/nginx/html
# Any unprivileged UID works: nginx only reads the site and writes to
# /tmp. Numeric so Kubernetes runAsNonRoot can verify it.
USER 10101:10101
EXPOSE 8080
CMD ["nginx", "-g", "daemon off;"]
