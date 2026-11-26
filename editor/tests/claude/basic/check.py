# The second request: the first answer sent back as it came (its thinking
# block's signature too), then one message of every tool's result, in order.
import json
r1 = json.load(open("request-1.json"))
r2 = json.load(open("request-2.json"))
a1 = json.load(open("1.json"))
assert r1["model"] == "claude-opus-5-5" and r1["fallbacks"] == "default", r1["model"]
assert [t["name"] for t in r1["tools"]][:3] == ["editor_state", "list_buffers", "read_buffer"]
assert "Heist" in r1["system"]
assert r1["messages"] == [{"role": "user", "content": "hello"}], r1["messages"]
ms = r2["messages"]
assert ms[:2] == [r1["messages"][0], {"role": "assistant", "content": a1["content"]}], ms[1]
res = ms[2]["content"]
assert ms[2]["role"] == "user" and [b["tool_use_id"] for b in res] == ["toolu_%d" % i for i in range(1, 7)]
text = {b["tool_use_id"]: b["content"] for b in res}
err = {b["tool_use_id"] for b in res if b.get("is_error")}
assert "* *claude*" in text["toolu_1"] and "a.txt" in text["toolu_1"], text["toolu_1"]
assert text["toolu_2"].startswith("1\talpha\n2\tgamma\n"), text["toolu_2"]
assert text["toolu_3"] == '"xy"', text["toolu_3"]
assert text["toolu_4"] == "Replaced, at line 1, column 1", text["toolu_4"]
assert text["toolu_5"].startswith("claude-reset"), text["toolu_5"]
assert err == {"toolu_6"}, err
