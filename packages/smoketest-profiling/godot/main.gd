extends Node

# Starts and stops the engine with the extension loaded. The check of the flake
# then looks for the profile (gdextension.prof) which the runtime system writes
# on exit, as the extension is built for profiling.


func _ready() -> void:
	print("[SMOKE] PASS")
	get_tree().quit()
