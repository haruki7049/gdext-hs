extends Node

# Leaves objects of the extension which only Haskell refers to when the engine
# shuts down: a ValueBox which the ValueNode of the scene keeps, and two
# ValueBoxes which keep each other, a cycle of references which is never freed.
# The engine releases what Haskell still holds while it shuts down. That it
# does so without crashing is checked by its exit code: an object of the
# extension which was released after its class had been unregistered crashed
# the engine on its way out.


func _ready() -> void:
	var problems := []
	var box = ValueBox.new()
	box.keep(42)
	$Node.keep(box)
	if $Node.kept().kept() != 42:
		problems.append("the node did not keep the box")
	var first = ValueBox.new()
	var second = ValueBox.new()
	first.keep(second)
	second.keep(first)
	if first.kept() != second or second.kept() != first:
		problems.append("the boxes did not keep each other")
	if problems.is_empty():
		print("[SMOKE] PASS")
	else:
		print("[SMOKE] FAIL: %s" % [problems])
	get_tree().quit()
