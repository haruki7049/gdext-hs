@tool
extends EditorPlugin

# Reloads the extension twice, and checks the objects of the classes of
# Reload.hs, which are made before. In the editor, new() makes an object with a
# Haskell state, and ClassDB.instantiate() a placeholder without one.

const EXTENSION := "res://reload.gdextension"

var failures: Array[String] = []


func check(what: String, got, expected) -> void:
	if got != expected:
		failures.append("%s: expected %s, got %s" % [what, expected, got])


func _enter_tree() -> void:
	# The import of the project runs the plugins too.
	if OS.get_environment("RELOAD_SMOKE") == "1":
		run.call_deferred()


func run() -> void:
	await get_tree().process_frame

	var ready_child = ReloadedChild.new()
	ready_child.label = "first"
	add_child(ready_child)
	ready_child.label = "kept"
	ready_child.touch()
	check("log before the reload", ready_child.child_log(), "made with first|ready|touched")

	var waiting_child = ReloadedChild.new()
	waiting_child.label = "waiting"

	var placeholder = ClassDB.instantiate("Reloaded")
	placeholder.label = "placeholder"

	for i in 2:
		var suffix := " after reload %d" % (i + 1)
		var status := GDExtensionManager.reload_extension(EXTENSION)
		check("status" + suffix, status, GDExtensionManager.LOAD_STATUS_OK)
		check("class" + suffix, ready_child.get_class(), "ReloadedChild")
		check("label" + suffix, ready_child.label, "kept")
		# The state is a new one, made from the restored label without _ready.
		check("log" + suffix, ready_child.child_log(), "made with kept")
		ready_child.touch()
		check("touched log" + suffix, ready_child.child_log(), "made with kept|touched")
		check("label of the placeholder" + suffix, placeholder.label, "placeholder")
		# Each reload runs beforeUnload of the derived class first. The waiting
		# child has no state of its own class yet.
		check("unloads" + suffix, Engine.get_meta("unloads_kept", ""), "child;base;".repeat(i + 1))
		check("unloads of the waiting child" + suffix, Engine.get_meta("unloads_waiting", ""), "base;".repeat(i + 1))
		check("unloads of the placeholder" + suffix, Engine.get_meta("unloads_placeholder", ""), "")

	# A node which has not been ready makes its state in _ready as usual.
	add_child(waiting_child)
	check("log of the waiting child", waiting_child.child_log(), "made with waiting|ready")

	ready_child.free()
	waiting_child.free()
	placeholder.free()

	if failures.is_empty():
		print("[SMOKE] PASS")
	else:
		print("[SMOKE] FAIL: " + "; ".join(failures))
	get_tree().quit()
