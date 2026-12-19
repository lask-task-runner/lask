{{/* The image tag, failing the render when it is not set. */}}
{{- define "webapp.tag" -}}
{{- required "image.tag is required: pass --set image.tag=<tag> (e.g. v1.5.0)" .Values.image.tag -}}
{{- end -}}

{{/* Labels shared by every resource; pass a dict with root and component. */}}
{{- define "webapp.labels" -}}
app.kubernetes.io/name: {{ .component }}
app.kubernetes.io/part-of: webapp
app.kubernetes.io/instance: {{ .root.Release.Name }}
app.kubernetes.io/version: {{ include "webapp.tag" .root | quote }}
app.kubernetes.io/managed-by: {{ .root.Release.Service }}
helm.sh/chart: {{ .root.Chart.Name }}-{{ .root.Chart.Version }}
webapp/environment: {{ .root.Values.environment }}
{{- end -}}

{{- define "webapp.selector" -}}
app.kubernetes.io/name: {{ .component }}
app.kubernetes.io/instance: {{ .root.Release.Name }}
{{- end -}}

{{/* Pod-level hardening shared by api and web. */}}
{{- define "webapp.podSecurity" -}}
automountServiceAccountToken: false
securityContext:
  runAsNonRoot: true
  seccompProfile:
    type: RuntimeDefault
{{- end -}}

{{/* Container-level hardening shared by api and web. */}}
{{- define "webapp.containerSecurity" -}}
securityContext:
  allowPrivilegeEscalation: false
  readOnlyRootFilesystem: true
  capabilities:
    drop: ["ALL"]
{{- end -}}
