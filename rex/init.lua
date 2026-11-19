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

-- One tab per project under ~/dev. The switcher remembers which window it opened
-- for each project (by window ID, so renaming the tab doesn't matter), jumps to it
-- while it exists, and opens a new shell tab there otherwise.
local projects_dir = os.getenv("HOME") .. "/dev"
local state_dir = (os.getenv("XDG_STATE_HOME") or (os.getenv("HOME") .. "/.local/state")) .. "/rex"
local state_file = state_dir .. "/projects.json"

local function load_tabs()
	local f = io.open(state_file, "r")
	if f == nil then
		return {}
	end
	local ok, tabs = pcall(rex.json.decode, f:read("*a"))
	f:close()
	return ok and type(tabs) == "table" and tabs or {}
end

local function save_tabs(tabs)
	rex.exec({ "mkdir", "-p", state_dir })
	local f = io.open(state_file, "w")
	if f == nil then
		rex.log("warn", "project: cannot write " .. state_file)
		return
	end
	f:write(rex.json.encode(tabs))
	f:close()
end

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

		local view, err = rex.session.view({})
		if view == nil then
			rex.log("warn", "project: " .. tostring(err))
			return
		end
		local tabs = load_tabs()
		for _, window in ipairs(view.windows) do
			if window.window_id == tabs[dir] then
				rex.session.focus_window({ window_id = window.window_id })
				return
			end
		end

		local created, create_err = rex.session.new_window({
			window_label = dir:match("([^/]+)$"),
			layout = rex.layout.block({
				flavor = "com.superlogical.terminal.shell",
				options = { cwd = dir },
			}),
		})
		if created == nil then
			rex.log("warn", "project: " .. tostring(create_err))
			return
		end
		tabs[dir] = created.window_id
		save_tabs(tabs)
	end,
})

rex.bind("cmd+p", "project")

-- Give every pane in the current tab an equal share of the window.
rex.bind("alt+cmd+=", "pane.balance")
