FROM python:3.15.3-alpine3.25

ENV PYTHONDONTWRITEBYTECODE=1 \
    PYTHONUNBUFFERED=1

WORKDIR /app

COPY requirements.txt .
RUN pip install --no-cache-dir --root-user-action=ignore -r requirements.txt \
 && adduser -D -H -u 10001 app

COPY handler.py server.py ./

# Numeric UID so Kubernetes runAsNonRoot can verify it.
USER 10001
EXPOSE 8080
CMD ["python", "server.py"]
