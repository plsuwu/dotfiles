return {
	"MagicDuck/grug-far.nvim",
	opts = {},
	keys = {
		{
			"<leader>sR",
			function()
				require("grug-far").open({
					startCursorRow = 2,
					prefills = { search = vim.fn.expand("<cword>"), flags = "--word-regexp" },
				})
			end,
			desc = "[S]earch and [R]eplace in project",
		},
	},
}
