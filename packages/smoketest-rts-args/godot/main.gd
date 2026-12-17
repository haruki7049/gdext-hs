extends Node

# Reads what the runtime system was started with, which the extension wrote as
# project settings. The extension is built with the RTS argument -A4m, and the
# check which runs this scene sets GHCRTS="-N3 -A8m": -N3 is only in GHCRTS, so
# it has to apply, while -A is in both, so the one of the build has to win. Run
# the scene by hand with the same GHCRTS.


func _ready() -> void:
	var problems := []
	var capabilities = ProjectSettings.get_setting("gdext_hs/capabilities", -1)
	if capabilities != 3:
		problems.append("GHCRTS did not set 3 capabilities: %s" % [capabilities])
	var blocks = ProjectSettings.get_setting("gdext_hs/alloc_area_blocks", -1)
	if blocks != 1024:
		problems.append("the argument of the build (-A4m, 1024 blocks) did not win: %s" % [blocks])
	if problems.is_empty():
		print("[SMOKE] PASS")
	else:
		print("[SMOKE] FAIL: %s" % [problems])
	get_tree().quit()
