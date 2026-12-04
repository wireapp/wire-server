#!/usr/bin/env sh

exec_until_ready() {
    cmd=$1
    until $cmd; do echo 'service not ready yet'; sleep 1; done
    return 0
}

create_vhost() {
  vhost="$1"
  exec_until_ready "curl --cacert /etc/rabbitmq-ca.pem -u $RABBITMQ_USERNAME:$RABBITMQ_PASSWORD -X PUT https://rabbitmq:15671/api/vhosts/$vhost"
  return 0
}

echo 'Creating RabbitMQ resources'

create_vhost backendA
create_vhost backendB
create_vhost d1.example.com
create_vhost d2.example.com
create_vhost d3.example.com
create_vhost federation-v0
create_vhost federation-v1
create_vhost federation-v2
create_vhost federation-v3
create_vhost federation-v4

echo 'RabbitMQ resources created successfully!'
