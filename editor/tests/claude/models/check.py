# The model changed between questions: each request names its model; only
# the model that has fallbacks asks for them; the conversation goes on
# whole, the first model's thinking block kept for the second.
import json
r1 = json.load(open("request-1.json"))
r2 = json.load(open("request-2.json"))
a1 = json.load(open("1.json"))
assert r1["model"] == "claude-haiku-5-5" and "fallbacks" not in r1, (r1["model"], r1.get("fallbacks"))
assert r2["model"] == "claude-sonnet-5-5" and r2["fallbacks"] == "default", r2["model"]
assert r2["messages"] == [{"role": "user", "content": "one"},
                          {"role": "assistant", "content": a1["content"]},
                          {"role": "user", "content": "two"}], r2["messages"]
