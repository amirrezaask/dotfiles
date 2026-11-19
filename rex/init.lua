rex.action({
	name = "scratch",
	title = "Amirreza",
	run = function(ctx, args)
		rex.session.new_window({
			layout = rex.layout.block({
				flavor = "com.superlogical.terminal.shell",
			}),
		})
	end,
})

-- One tab per project under ~/dev. The tab is labelled with the folder name,
-- so the picker jumps to that tab when it exists and opens a shell there otherwise.
local projects_dir = os.getenv("HOME") .. "/dev"

local function list_projects()
	local r = rex.exec({ "find", projects_dir, "-mindepth", "1", "-maxdepth", "1", "-type", "d", "-not", "-name", ".*" })
	local items = {}
	if not (r and r.ok) then
		return items
	end
	for path in r.stdout:gmatch("[^\n]+") do
		table.insert(items, { id = path, title = path:match("([^/]+)$"), subtitle = "~/dev", icon = "folder" })
	end
	table.sort(items, function(a, b)
		return a.title:lower() < b.title:lower()
	end)
	return items
end

rex.action({
	name = "project",
	title = "Switch Project…",
	keywords = "project open tab workspace",
	run = function(ctx, args)
		local dir = rex.ui.pick({ title = "Project", placeholder = "Filter projects", items = list_projects() })
		if dir == nil then
			return
		end
		local name = dir:match("([^/]+)$")

		local view, err = rex.session.view({})
		if view == nil then
			rex.log("warn", "project: " .. tostring(err))
			return
		end
		for _, window in ipairs(view.windows) do
			if window.label == name then
				rex.session.focus_window({ window_id = window.window_id })
				return
			end
		end

		rex.session.new_window({
			window_label = name,
			layout = rex.layout.block({
				flavor = "com.superlogical.terminal.shell",
				options = { cwd = dir },
			}),
		})
	end,
})

rex.bind("cmd+p", "project")
