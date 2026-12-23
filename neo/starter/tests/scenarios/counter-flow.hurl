POST http://localhost:8080/commands/create-counter
Content-Type: application/json
{
  "label": "downloads"
}

HTTP 200
[Captures]
counter_id: jsonpath "$.entityId"
[Asserts]
jsonpath "$.entityId" matches /^[0-9a-f-]{36}$/

POST http://localhost:8080/commands/increment-counter
Content-Type: application/json
{
  "entityId": "{{counter_id}}",
  "amount": 1
}

HTTP 200

POST http://localhost:8080/commands/increment-counter
Content-Type: application/json
{
  "entityId": "{{counter_id}}",
  "amount": 1
}

HTTP 200

POST http://localhost:8080/commands/decrement-counter
Content-Type: application/json
{
  "entityId": "{{counter_id}}",
  "amount": 1
}

HTTP 200

GET http://localhost:8080/queries/counter-view
[Query]
q: .counterId == "{{counter_id}}"
[Options]
retry: 10
retry-interval: 200

HTTP 200
[Asserts]
jsonpath "$.items" count == 1
jsonpath "$.items[0].counterId" == "{{counter_id}}"
jsonpath "$.items[0].value" == 1
jsonpath "$.items[0].label" == "downloads"

GET http://localhost:8080/queries/counter-view/{{counter_id}}
[Options]
retry: 10
retry-interval: 200

HTTP 200
[Asserts]
jsonpath "$.counterId" == "{{counter_id}}"
jsonpath "$.value" == 1
jsonpath "$.label" == "downloads"

POST http://localhost:8080/commands/create-counter
Content-Type: application/json
{
  "label": ""
}

HTTP 400
[Asserts]
jsonpath "$.tag" == "Rejected"
jsonpath "$.reason" == "Label cannot be empty"
