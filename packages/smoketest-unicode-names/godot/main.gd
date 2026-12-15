extends Node

# Uses the method, property, signal and argument of UnicodeNames, which are
# named in Japanese, by those names.

var heard: Array[int] = []


func _ready() -> void:
	var node = $Node
	var problems: Array[String] = []
	if not node.has_method("ジャンプ"):
		problems.append("no method ジャンプ")
	if not node.has_signal("跳んだ"):
		problems.append("no signal 跳んだ")
	var arguments: Array = []
	for m in ClassDB.class_get_method_list("UnicodeNames", true):
		if m.name == "ジャンプ":
			arguments = m.args.map(func(a): return a.name)
	if arguments != ["高さ"]:
		problems.append("the arguments of ジャンプ are %s" % [arguments])
	if node.get("速さ") != 3:
		problems.append("速さ is %s, not 3" % [node.get("速さ")])
	node.set("速さ", 5)
	if node.get("速さ") != 5:
		problems.append("速さ is %s after setting it to 5" % [node.get("速さ")])
	if node.has_signal("跳んだ"):
		node.connect("跳んだ", func(height: int): heard.append(height))
	if node.has_method("ジャンプ"):
		var got = node.call("ジャンプ", 4)
		if got != 40:
			problems.append("ジャンプ returned %s, not 40" % [got])
	if heard != [4]:
		problems.append("the script heard %s" % [heard])
	if node.received() != "跳んだ 4":
		problems.append("Haskell received %s" % [node.received()])
	# A NUL does not cut the text which goes to the engine or comes from it: it
	# becomes U+FFFD, as it does in GDScript.
	var made = node.make_nul()
	if made.length() != 3 or made[0] != "a" or made[1] != char(0xFFFD) or made[2] != "b":
		problems.append("make_nul gave %s" % [made.to_utf32_buffer()])
	# A lone surrogate does not make the call fail: it becomes U+FFFD too.
	var lone = node.make_lone()
	if lone.length() != 3 or lone[0] != "a" or lone[1] != char(0xFFFD) or lone[2] != "z":
		problems.append("make_lone gave %s" % [lone.to_utf32_buffer()])
	var codes = node.codes("a" + char(0) + "b")
	if codes != "[97,65533,98]":
		problems.append("Haskell got the code points %s" % [codes])
	# The same new names from several threads at once give one pointer each.
	var split = node.race_names()
	if split != 0:
		problems.append("%s names were made more than once" % [split])
	if problems.is_empty():
		print("[SMOKE] PASS")
	else:
		print("[SMOKE] FAIL: %s" % [", ".join(problems)])
	get_tree().quit()
