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
	var adder = holder.make_adder()
	if adder.get_argument_count() != 2 or adder.call(2, 3) != 5:
		problems.append("the adder has %s arguments" % [adder.get_argument_count()])
	var bound = adder.bind(10)
	if bound.get_argument_count() != 1 or bound.call(5) != 15:
		problems.append("the bound adder has %s arguments" % [bound.get_argument_count()])
	if problems.is_empty():
		print("[SMOKE] PASS")
	else:
		print("[SMOKE] FAIL: %s" % [problems])
	get_tree().quit()
