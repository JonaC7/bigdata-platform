#!/bin/bash
echo "=== Iniciando BigData Platform ==="

# 1. Iniciar Minikube
minikube start --driver=docker --memory=6144 --cpus=4

# 2. Esperar que los pods estén Running
echo "Esperando pods..."
kubectl wait --for=condition=ready pod -l tier=frontend --timeout=120s 2>/dev/null || sleep 30

# 3. Crear directorio de logs
kubectl exec deployment/bigdata-frontend -- mkdir -p /var/log/shiny-server 2>/dev/null

# 4. Aumentar límite de upload a 5 GB
POD=$(kubectl get pod -l tier=frontend --field-selector=status.phase=Running -o jsonpath='{.items[0].metadata.name}')
kubectl exec $POD -- sed -i '1s/^/options(shiny.maxRequestSize = 5000 * 1024^2)\n/' /srv/shiny-server/bigdata/server.R

# 5. Aplicar CSS oscuro a tablas y copiar ui.R al pod
sed -i 's|table.dataTable { color: #ccc !important; }|table.dataTable { color: #cccccc !important; background-color: #0d0d0d !important; }\n        table.dataTable thead th { background-color: #111111 !important; color: #00ff88 !important; border-bottom: 2px solid #00ff88 !important; }\n        table.dataTable tbody tr { background-color: #0d0d0d !important; }\n        table.dataTable tbody tr.odd { background-color: #111111 !important; }\n        table.dataTable tbody tr.even { background-color: #0d0d0d !important; }\n        table.dataTable tbody tr:hover { background-color: #1a1a1a !important; color: #00ff88 !important; }\n        table.dataTable tbody td { border-color: #2a2a2a !important; color: #cccccc !important; }\n        .dataTables_wrapper { background-color: #0d0d0d !important; }\n        .dataTables_wrapper select, .dataTables_wrapper input { background-color: #1a1a1a !important; color: #cccccc !important; border: 1px solid #333 !important; }|' ~/bigdata-platform/frontend/ui.R 2>/dev/null
kubectl cp ~/bigdata-platform/frontend/ui.R $POD:/srv/shiny-server/bigdata/ui.R

# 6. Reiniciar Shiny
kubectl exec $POD -- kill -HUP 1

echo ""
echo "=== Plataforma lista ==="
echo "URL: http://bigdata.local/bigdata/"
# 7. Sincronizar nginx log al nodo Minikube en segundo plano
echo "Iniciando sincronización de logs nginx..."
while true; do
  minikube cp /var/log/nginx/access.log /mnt/nginx-logs/access.log 2>/dev/null
  sleep 5
done &
echo "Sincronización activa (PID: $!)"
