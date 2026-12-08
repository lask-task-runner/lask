import test from "node:test"; import pad from "left-pad-ng"; test("pads", () => { if (pad("1", 3) !== "  1") throw 0; });
