extends Node

# Reads the project setting which the setup of the extension left, to know that
# the extension was loaded. The check of the flake then looks for the profile
# (gdextension.prof) which the runtime system writes on exit, as the extension is
# built for profiling.


func _ready() -> void:
	if ProjectSettings.get_setting("gdext_hs/setup_ran", false) == true:
		print("[SMOKE] PASS")
	else:
		print("[SMOKE] FAIL: the setup of the extension did not run")
	get_tree().quit()
