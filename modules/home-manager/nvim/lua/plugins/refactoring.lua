-- (i will never remember this):
-- in normal mode, `re`, `rv`, `ri` and `rI` wait for a motion or text object.
-- e.g.
--    `<leader>reip` extracts the current paragraph.
return {
	"ThePrimeagen/refactoring.nvim",
	dependencies = { "lewis6991/async.nvim" },
	lazy = false,
	keys = {
		{
			"<leader>re",
			function()
				return require("refactoring").extract_func()
			end,
			mode = { "n", "x" },
			expr = true,
			desc = "[r]efactor: [e]xtract function",
		},
		{
			"<leader>rv",
			function()
				return require("refactoring").extract_var()
			end,
			mode = { "n", "x" },
			expr = true,
			desc = "[r]efactor: extract [v]ariable",
		},
		{
			"<leader>ri",
			function()
				return require("refactoring").inline_var()
			end,
			mode = { "n", "x" },
			expr = true,
			desc = "[r]efactor: [i]nline variable",
		},
		{
			"<leader>rI",
			function()
				return require("refactoring").inline_func()
			end,
			mode = { "n", "x" },
			expr = true,
			desc = "[r]efactor: [I]nline function",
		},
	},
}
