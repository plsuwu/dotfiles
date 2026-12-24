return {
	"antosha417/nvim-lsp-file-operations",
  -- load nvim-tree first
	dependencies = { "nvim-lua/plenary.nvim", "nvim-tree/nvim-tree.lua" },

	config = function()
		require("lsp-file-operations").setup()
		vim.lsp.config("*", {
			capabilities = require("lsp-file-operations").default_capabilities(),
		})
	end,
}
