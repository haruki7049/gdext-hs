extends Node

# Emits the signals of the SignalProbe with arguments which the engine converts
# to the types of the signals, an int for a float and a StringName for a String,
# and checks what the Haskell functions connected to them got.


func _ready() -> void:
	var probe = $Probe
	probe.await_hit()
	probe.emit_signal("hit", 3)
	probe.emit_signal("said", &"hello")
	# The order in which the functions run is not the point, so compare sorted.
	var expected := ["awaited hit 3.0", "hit 3.0", "said hello"]
	var received: String = probe.received()
	var got := Array(received.split("|", false))
	got.sort()
	if got == expected:
		print("[SMOKE] PASS")
	else:
		print("[SMOKE] FAIL: expected %s, received %s" % [expected, received])
	get_tree().quit()
