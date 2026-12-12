extends Node

# Gives the CallableHolder lambdas: one which it drops at once, and one which
# it keeps until the scene is freed. The script checks that the kept one still
# works. That the engine then shuts down without crashing is checked by its exit
# code: a lambda which Haskell released after the engine had finished GDScript
# corrupted its memory on the way out.


func _ready() -> void:
	var holder = $Holder
	var problems := []
	if holder.take(func(): return 1) != 1:
		problems.append("take did not return 1")
	holder.keep(func(): return 2)
	var kept = holder.kept()
	if not (kept is Callable and kept.call() == 2):
		problems.append("the kept lambda returned %s" % [kept])
	if problems.is_empty():
		print("[SMOKE] PASS")
	else:
		print("[SMOKE] FAIL: %s" % [problems])
	get_tree().quit()
