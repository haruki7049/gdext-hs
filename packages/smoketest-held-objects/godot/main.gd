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
	# A class which cannot make its state gives null, and leaves no object behind.
	var before = Performance.get_monitor(Performance.OBJECT_COUNT)
	for i in 3:
		var failed_ref = FailRef.new()
		var failed_node = FailNode.new()
		if failed_ref != null or failed_node != null:
			problems.append("an object was made without its state")
	var after = Performance.get_monitor(Performance.OBJECT_COUNT)
	if after != before:
		problems.append("%s objects were left behind" % [after - before])
	# An object which Haskell returns, or which the script gave it and it gave up,
	# is freed as soon as the script drops it, without a collection by GHC.
	var made = weakref($Node.make_ref())
	if made.get_ref() != null:
		problems.append("the object which Haskell returned is still alive")
	var given = RefCounted.new()
	var watched = weakref(given)
	$Node.let_go(given)
	if given.get_reference_count() != 1:
		problems.append("the script has %s references after let_go" % [given.get_reference_count()])
	given = null
	if watched.get_ref() != null:
		problems.append("the object which Haskell let go of is still alive")
	if problems.is_empty():
		print("[SMOKE] PASS")
	else:
		print("[SMOKE] FAIL: %s" % [problems])
	get_tree().quit()
