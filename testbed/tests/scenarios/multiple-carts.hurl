# Multiple Carts - Isolation Test
# Creates multiple carts and verifies each appears independently in query

# Step 1: Create first cart
POST http://localhost:8080/commands/create-cart
[]

HTTP/1.1 200
[Captures]
cart_1_id: jsonpath "$.entityId"

# Step 2: Create second cart
POST http://localhost:8080/commands/create-cart
[]

HTTP/1.1 200
[Captures]
cart_2_id: jsonpath "$.entityId"

[Asserts]
# Second cart should have different ID than first
jsonpath "$.entityId" != {{cart_1_id}}

# Step 3: Create third cart
POST http://localhost:8080/commands/create-cart
[]

HTTP/1.1 200
[Captures]
cart_3_id: jsonpath "$.entityId"

[Asserts]
# Third cart should have different ID than first two
jsonpath "$.entityId" != {{cart_1_id}}
jsonpath "$.entityId" != {{cart_2_id}}

# Step 4: Query and verify all three carts exist independently
# Use retry to handle eventual consistency
GET http://localhost:8080/queries/cart-summary
[Options]
retry: 5
retry-interval: 100

HTTP/1.1 200
Content-Type: application/json

[Asserts]
# All three carts should exist in results
jsonpath "$.items[?(@.cartSummaryId == '{{cart_1_id}}')]" isObject
jsonpath "$.items[?(@.cartSummaryId == '{{cart_2_id}}')]" isObject
jsonpath "$.items[?(@.cartSummaryId == '{{cart_3_id}}')]" isObject

# All should be empty (initial state)
jsonpath "$.items[?(@.cartSummaryId == '{{cart_1_id}}')].isEmpty" == true
jsonpath "$.items[?(@.cartSummaryId == '{{cart_2_id}}')].isEmpty" == true
jsonpath "$.items[?(@.cartSummaryId == '{{cart_3_id}}')].isEmpty" == true

# All should have zero items
jsonpath "$.items[?(@.cartSummaryId == '{{cart_1_id}}')].itemCount" == 0
jsonpath "$.items[?(@.cartSummaryId == '{{cart_2_id}}')].itemCount" == 0
jsonpath "$.items[?(@.cartSummaryId == '{{cart_3_id}}')].itemCount" == 0
