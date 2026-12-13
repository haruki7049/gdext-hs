extends Node

# Reads the project settings which the extension wrote: one by the action which
# runs when the engine initializes the servers level, and one by the setup of
# the scene level, which records whether the first one was there by then.


func _ready() -> void:
	var problems := []
	if ProjectSettings.get_setting("gdext_hs/early_ran", "") == "":
		problems.append("the early action did not run")
	if ProjectSettings.get_setting("gdext_hs/setup_saw_early", false) != true:
		problems.append("the setup did not run after the early action")
	if problems.is_empty():
		print("[SMOKE] PASS")
	else:
		print("[SMOKE] FAIL: %s" % [problems])
	get_tree().quit()
