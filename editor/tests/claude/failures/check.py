# A fault in a tool's turn is that tool's error, the others still run; an
# API error ends the turn, and the question is forgotten: the next request
# has only the next question.
import json
r2 = json.load(open("request-2.json"))
r3 = json.load(open("request-3.json"))
res = r2["messages"][2]["content"]
assert [b.get("is_error", False) for b in res] == [True, True, True], res
assert "boom" in res[0]["content"], res[0]
assert res[1]["content"] == "No buffer no-such", res[1]
assert r3["messages"] == [{"role": "user", "content": "second"}], r3["messages"]
