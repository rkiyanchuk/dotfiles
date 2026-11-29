-- Rex configuration. Check with `rex config check`, apply with
-- `rex config reload`.
--
-- Appearance, font, theme, and other app settings are not configurable here
-- yet: Rex keeps them in macOS preferences (com.superlogical.rex), and
-- `rex.set` currently covers only resume rules.

-- HOSTS

rex.host{
  id = "host:3c56f358-5f09-401c-8021-17b081f54472",
  label = "rpi",
  icon = "server.rack",
  endpoints = { "ssh://rpi" },
}
