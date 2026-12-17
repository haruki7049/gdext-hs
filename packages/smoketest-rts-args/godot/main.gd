extends Node

# Reads what the runtime system was started with, which the extension wrote as
# project settings. The extension is built with the RTS argument -A4m, and the
# check which runs this scene sets GHCRTS="-N3 -A8m": -N3 is only in GHCRTS, so
# it has to apply, while -A is in both, so the one of the build has to win. Run
# the scene by hand with the same GHCRTS.
#
# The arguments given to the runtime on its command line win over GHCRTS (GHC
# User's Guide, "Runtime system (RTS) options"), and the extension passes the ones
# of its build that way. -A4m is 4 MiB, which is 1024 blocks of the 4 KiB which
# the block allocator of the runtime uses.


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
