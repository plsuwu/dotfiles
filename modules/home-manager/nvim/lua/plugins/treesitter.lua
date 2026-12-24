return {
	"nvim-treesitter/nvim-treesitter",
	lazy = false,
	builder = ":TSUpdate",

	config = function()
		vim.filetype.add({
			extension = {
				alloy = "alloy",
			},
			filename = {
				["grafana.alloy"] = "alloy",
			},
			pattern = {
				["*.alloy"] = "alloy",
			},
		})

		vim.api.nvim_create_autocmd("User", {
			pattern = "TSUpdate",
			callback = function()
				require("nvim-treesitter.parsers").alloy = {
					install_info = {
						url = "https://github.com/mattsre/tree-sitter-alloy",
					},
				}
			end,
		})

    vim.api.nvim_create_autocmd("FileType", {
      callback = function(args)
        pcall(vim.treesitter.start, args.buf)
      end,
    })
	end,
}
