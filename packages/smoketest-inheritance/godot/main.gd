extends Node

# Checks the classes of Inheritance.hs, which are derived from other classes of
# the extension, after their _ready has run, and makes and frees objects of
# them.

var failures: Array[String] = []


func check(what: String, got, expected) -> void:
	if got != expected:
		failures.append("%s: expected %s, got %s" % [what, expected, got])


func _ready() -> void:
	var child = $Child
	check("Child is Walker", child is Walker, true)
	check("Child is WalkerChild", child is WalkerChild, true)
	check("log of Walker of Child", child.walker_log(), "walker ready")
	check(
		"log of Child",
		child.child_log(),
		"child made|child ready|walker from the scene after walker ready"
	)
	check("speed of Child", child.speed, 1.5)
	child.speed = 2.5
	check("changed speed of Child", child.speed, 2.5)

	var plain = $Plain
	check("Plain is Walker", plain is Walker, true)
	check("log of Walker of Plain", plain.walker_log(), "walker ready")

	var grand_child = $GrandChild
	check("GrandChild is WalkerChild", grand_child is WalkerChild, true)
	check("log of Walker of GrandChild", grand_child.walker_log(), "walker ready")
	check(
		"log of Child of GrandChild",
		grand_child.child_log(),
		"child made|child ready|walker walker after walker ready"
	)
	check("log of GrandChild", grand_child.grand_child_log(), "grand child made")

	for name in ["Walker", "WalkerChild", "WalkerPlain", "WalkerGrandChild"]:
		var made = ClassDB.instantiate(name)
		check("class of a new " + name, made.get_class(), name)
		check("label of a new " + name, made.label, "walker")
		made.free()

	if failures.is_empty():
		print("[SMOKE] PASS")
	else:
		print("[SMOKE] FAIL: " + "; ".join(failures))
	get_tree().quit()
