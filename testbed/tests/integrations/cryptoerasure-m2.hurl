GET http://127.0.0.1:8181/fixture/jwt

HTTP/1.1 200
[Captures]
jwt: jsonpath "$.accessToken"

GET http://127.0.0.1:8081/openapi.json

HTTP/1.1 200
[Asserts]
jsonpath "$.paths['/queries/owned-protected-view'].get.responses['200'].content['application/json'].schema.properties.items.items.properties.firstSecret.oneOf[0].properties.contents.properties.name.type" == "string"
jsonpath "$.paths['/queries/owned-protected-view'].get.responses['200'].content['application/json'].schema.properties.items.items.properties.firstSecret.oneOf[0].properties.contents.properties.aliases.type" == "array"
jsonpath "$.paths['/queries/owned-protected-view'].get.responses['200'].content['application/json'].schema.properties.items.items.properties.firstSecret.oneOf[0].required[1]" == "contents"
jsonpath "$.paths['/queries/owned-protected-view'].get.responses['200'].content['application/json'].schema.properties.items.items.properties.firstSecret.oneOf[0].properties.name" not exists

POST http://127.0.0.1:8081/commands/create-owned-protected
Authorization: Bearer {{jwt}}
[]

HTTP/1.1 200
[Captures]
case_id: jsonpath "$.entityId"
[Asserts]
jsonpath "$.tag" == "Accepted"

GET http://127.0.0.1:8081/queries/owned-protected-view
Authorization: Bearer {{jwt}}
[Options]
retry: 20
retry-interval: 100ms

HTTP/1.1 200
[Captures]
reference: jsonpath "$.items[?(@.caseId == '{{case_id}}')].firstReference"
[Asserts]
jsonpath "$.items[?(@.caseId == '{{case_id}}')].firstSecret.tag" == "Available"
jsonpath "$.items[?(@.caseId == '{{case_id}}')].firstSecret.contents.name" == "Álvaro ñ 😀"
jsonpath "$.items[?(@.caseId == '{{case_id}}')].firstSecret.contents.aliases[0]" == null
jsonpath "$.items[?(@.caseId == '{{case_id}}')].firstSecret.contents.aliases[1]" == "café"
jsonpath "$.items[?(@.caseId == '{{case_id}}')].caseStatus" == "open"
jsonpath "$.items[?(@.caseId == '{{case_id}}')].secondSecret.tag" == "Available"
jsonpath "$.items[?(@.caseId == '{{case_id}}')].erasureStatus" == "not-requested"

POST http://127.0.0.1:8081/commands/request-erasure
Authorization: Bearer {{jwt}}
{
  "tag": "RequestFirstErasure",
  "caseId": "{{case_id}}",
  "reference": "not-the-owned-reference",
  "rejectResult": false,
  "simulateUnknownReference": false
}

HTTP/1.1 400
[Asserts]
jsonpath "$.tag" == "Rejected"

POST http://127.0.0.1:8081/commands/request-erasure
Authorization: Bearer {{jwt}}
{
  "tag": "RequestFirstErasure",
  "caseId": "{{case_id}}",
  "reference": "{{reference}}",
  "rejectResult": true,
  "simulateUnknownReference": false
}

HTTP/1.1 200
[Asserts]
jsonpath "$.tag" == "Accepted"

GET http://127.0.0.1:8081/queries/owned-protected-view
Authorization: Bearer {{jwt}}
[Options]
retry: 20
retry-interval: 100ms

HTTP/1.1 200
[Asserts]
jsonpath "$.items[?(@.caseId == '{{case_id}}')].firstSecret.tag" == "Erased"
jsonpath "$.items[?(@.caseId == '{{case_id}}')].secondSecret.tag" == "Available"
jsonpath "$.items[?(@.caseId == '{{case_id}}')].erasureStatus" == "pending"

POST http://127.0.0.1:8081/commands/request-erasure
Authorization: Bearer {{jwt}}
{
  "tag": "RetryFirstErasure",
  "caseId": "{{case_id}}"
}

HTTP/1.1 200
[Asserts]
jsonpath "$.tag" == "Accepted"

GET http://127.0.0.1:8081/queries/owned-protected-view
Authorization: Bearer {{jwt}}
[Options]
retry: 30
retry-interval: 100ms

HTTP/1.1 200
[Asserts]
jsonpath "$.items[?(@.caseId == '{{case_id}}')].firstSecret.tag" == "Erased"
jsonpath "$.items[?(@.caseId == '{{case_id}}')].secondSecret.tag" == "Available"
jsonpath "$.items[?(@.caseId == '{{case_id}}')].erasureStatus" == "completed"
jsonpath "$.items[?(@.caseId == '{{case_id}}')].caseStatus" == "open"
jsonpath "$.items[?(@.caseId == '{{case_id}}')].staleSecret.tag" == "Erased"
jsonpath "$.items[?(@.caseId == '{{case_id}}')].wasAlreadyErased" == true

POST http://127.0.0.1:8081/commands/create-owned-protected
Authorization: Bearer {{jwt}}
[]

HTTP/1.1 200
[Captures]
other_case_id: jsonpath "$.entityId"

GET http://127.0.0.1:8081/queries/owned-protected-view
Authorization: Bearer {{jwt}}
[Options]
retry: 20
retry-interval: 100ms

HTTP/1.1 200
[Captures]
other_reference: jsonpath "$.items[?(@.caseId == '{{other_case_id}}')].firstReference"

POST http://127.0.0.1:8081/commands/request-erasure
Authorization: Bearer {{jwt}}
{
  "tag": "RequestFirstErasure",
  "caseId": "{{other_case_id}}",
  "reference": "{{reference}}",
  "rejectResult": false,
  "simulateUnknownReference": false
}

HTTP/1.1 400
[Asserts]
jsonpath "$.tag" == "Rejected"

POST http://127.0.0.1:8081/commands/request-erasure
Authorization: Bearer {{jwt}}
{
  "tag": "RequestFirstErasure",
  "caseId": "{{other_case_id}}",
  "reference": "{{other_reference}}",
  "rejectResult": false,
  "simulateUnknownReference": false,
  "pauseAfterCommit": true
}

HTTP/1.1 200

GET http://127.0.0.1:8081/queries/owned-protected-view
Authorization: Bearer {{jwt}}
[Options]
retry: 30
retry-interval: 100ms

HTTP/1.1 200
[Asserts]
jsonpath "$.items[?(@.caseId == '{{other_case_id}}')].firstSecret.tag" == "Erased"
jsonpath "$.items[?(@.caseId == '{{other_case_id}}')].secondSecret.tag" == "Available"
jsonpath "$.items[?(@.caseId == '{{other_case_id}}')].erasureStatus" == "completed"
jsonpath "$.items[?(@.caseId == '{{other_case_id}}')].staleSecret.tag" == "Erased"
jsonpath "$.items[?(@.caseId == '{{other_case_id}}')].wasAlreadyErased" == false

POST http://127.0.0.1:8081/commands/create-owned-protected
Authorization: Bearer {{jwt}}
[]

HTTP/1.1 200
[Captures]
failure_case_id: jsonpath "$.entityId"

GET http://127.0.0.1:8081/queries/owned-protected-view
Authorization: Bearer {{jwt}}
[Options]
retry: 20
retry-interval: 100ms

HTTP/1.1 200
[Captures]
failure_reference: jsonpath "$.items[?(@.caseId == '{{failure_case_id}}')].firstReference"

POST http://127.0.0.1:8081/commands/request-erasure
Authorization: Bearer {{jwt}}
{
  "tag": "RequestFirstErasure",
  "caseId": "{{failure_case_id}}",
  "reference": "{{failure_reference}}",
  "rejectResult": false,
  "simulateUnknownReference": true
}

HTTP/1.1 200

GET http://127.0.0.1:8081/queries/owned-protected-view
Authorization: Bearer {{jwt}}
[Options]
retry: 30
retry-interval: 100ms

HTTP/1.1 200
[Asserts]
jsonpath "$.items[?(@.caseId == '{{failure_case_id}}')].erasureStatus" == "failed"
jsonpath "$.items[?(@.caseId == '{{failure_case_id}}')].failureReason" == "unknown reference"
jsonpath "$.items[?(@.caseId == '{{failure_case_id}}')].firstSecret.tag" == "Available"

POST http://127.0.0.1:8081/commands/request-erasure
Authorization: Bearer {{jwt}}
{
  "tag": "RetryFirstErasure",
  "caseId": "{{failure_case_id}}"
}

HTTP/1.1 200

GET http://127.0.0.1:8081/queries/owned-protected-view
Authorization: Bearer {{jwt}}
[Options]
retry: 30
retry-interval: 100ms

HTTP/1.1 200
[Asserts]
jsonpath "$.items[?(@.caseId == '{{failure_case_id}}')].erasureStatus" == "completed"
jsonpath "$.items[?(@.caseId == '{{failure_case_id}}')].wasAlreadyErased" == false
jsonpath "$.items[?(@.caseId == '{{failure_case_id}}')].firstSecret.tag" == "Erased"
