POST http://localhost:8080/commands/create-protected
[]

HTTP/1.1 200
[Captures]
protected_id: jsonpath "$.entityId"
[Asserts]
jsonpath "$.tag" == "Accepted"

GET http://localhost:8080/queries/protected-view
[Options]
retry: 10
retry-interval: 100

HTTP/1.1 200
[Asserts]
jsonpath "$.items[?(@.protectedId == '{{protected_id}}')]" isObject
jsonpath "$.items[?(@.protectedId == '{{protected_id}}')].firstSecret.tag" == "Available"
jsonpath "$.items[?(@.protectedId == '{{protected_id}}')].firstSecret.contents.name" == "Álvaro ñ 😀"
jsonpath "$.items[?(@.protectedId == '{{protected_id}}')].firstSecret.contents.aliases[0]" == null
jsonpath "$.items[?(@.protectedId == '{{protected_id}}')].firstSecret.contents.aliases[1]" == "café"
jsonpath "$.items[?(@.protectedId == '{{protected_id}}')].secondSecret.tag" == "Available"
jsonpath "$.items[?(@.protectedId == '{{protected_id}}')].mappedSecret.tag" == "Available"
jsonpath "$.items[?(@.protectedId == '{{protected_id}}')].mappedSecret.contents.name" == "Álvaro ñ 😀"
jsonpath "$.effectiveLimit" == 100
jsonpath "$.hasMore" == false
