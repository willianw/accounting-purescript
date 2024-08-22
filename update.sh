docker build -t accounting .
docker tag accounting qstech.azurecr.io/ecosystem/accounting:latest
docker push qstech.azurecr.io/ecosystem/accounting:latest
kubectl rollout restart deployment accounting