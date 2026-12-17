# Cart Summary Query - Idempotency
# Multiple queries should return consistent results

# Create a cart for a known data point
POST http://localhost:8080/commands/create-cart
[]

HTTP/1.1 200
[Captures]
known_cart_id: jsonpath "$.entityId"

# Query 1: Get baseline (with retry for eventual consistency)
GET http://localhost:8080/queries/cart-summary
[Options]
retry: 5
retry-interval: 100

HTTP/1.1 200
[Captures]
query_1_count: jsonpath "$.items" count

[Asserts]
jsonpath "$.items[?(@.cartSummaryId == '{{known_cart_id}}')]" isObject

# Query 2: Should have same or more carts (never fewer, data is append-only)
GET http://localhost:8080/queries/cart-summary
[Options]
retry: 5
retry-interval: 100

HTTP/1.1 200

[Asserts]
jsonpath "$.items" count >= {{query_1_count}}
jsonpath "$.items[?(@.cartSummaryId == '{{known_cart_id}}')]" isObject
# Values should be unchanged
jsonpath "$.items[?(@.cartSummaryId == '{{known_cart_id}}')].isEmpty" == true
jsonpath "$.items[?(@.cartSummaryId == '{{known_cart_id}}')].itemCount" == 0

# Query 3: One more time to confirm consistency
GET http://localhost:8080/queries/cart-summary
[Options]
retry: 5
retry-interval: 100

HTTP/1.1 200

[Asserts]
jsonpath "$.items" count >= {{query_1_count}}
jsonpath "$.items[?(@.cartSummaryId == '{{known_cart_id}}')]" isObject
jsonpath "$.items[?(@.cartSummaryId == '{{known_cart_id}}')].isEmpty" == true
jsonpath "$.items[?(@.cartSummaryId == '{{known_cart_id}}')].itemCount" == 0
