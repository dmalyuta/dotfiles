-- A Bluetooth output that connects while another one is connected starts at that one's volume,
-- so of two headsets that play the same thing (config/pipewire/50-bluetooth-headsets.conf)
-- neither is quiet beside the other. Only then: after that each is set by itself, as before.
-- Of several that are there already, the one that has been connected longest says the volume.
--
-- provision links this to ~/.local/share/wireplumber/scripts, and the .conf beside it, which has
-- WirePlumber run it, to ~/.config/wireplumber/wireplumber.conf.d (set_up_bluetooth_headsets).

-- How long after an output appears its volume is set, in ms: until then WirePlumber is still
-- giving it the volume it had the last time, and the headset says its own.
local SETTLE = 2000

local outputs = {} -- by a node's id: the order it connected in
local order = 0

Core.require_api("mixer", function(mixer)
  local function volume(id)
    local said = mixer:call("get-volume", id)
    return said and said.volume
  end

  -- The id of the output that has been connected longest, other than `id`.
  local function first(id)
    local found
    for other, n in pairs(outputs) do
      if other ~= id and (not found or n < outputs[found]) then
        found = other
      end
    end
    return found
  end

  -- Kept in a global, else it is collected and hears of nothing.
  bluetooth_outputs = ObjectManager {
    Interest {
      type = "node",
      Constraint { "media.class", "=", "Audio/Sink", type = "pw-global" },
      Constraint { "node.name", "matches", "bluez_output.*", type = "pw-global" },
    },
  }

  bluetooth_outputs:connect("object-added", function(_, node)
    local id = node["bound-id"]
    order = order + 1
    outputs[id] = order
    Core.timeout_add(SETTLE, function()
      local from = outputs[id] and first(id)
      -- Not from one that came after it: that one takes this one's.
      local level = from and outputs[from] < outputs[id] and volume(from)
      if level then
        mixer:call("set-volume", id, level)
      end
      return false
    end)
  end)

  bluetooth_outputs:connect("object-removed", function(_, node)
    outputs[node["bound-id"]] = nil
  end)

  bluetooth_outputs:activate()
end)
