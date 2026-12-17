extends Node

# Reads whether the runtime system of the extension has a capability for every
# processor, which the extension wrote as a project setting. The extension says
# nothing about the arguments, so the default -N has to apply. On a machine with
# one processor this holds without -N too.


func _ready() -> void:
	if ProjectSettings.get_setting("gdext_hs/uses_every_processor", false) == true:
		print("[SMOKE] PASS")
	else:
		print("[SMOKE] FAIL: the runtime system does not have a capability for every processor")
	get_tree().quit()
