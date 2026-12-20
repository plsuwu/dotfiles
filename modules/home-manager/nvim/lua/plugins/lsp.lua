return {
	{
		"folke/lazydev.nvim",
		ft = "lua",
	},
	{
		"neovim/nvim-lspconfig",
		dependencies = {
			{ "j-hui/fidget.nvim", opts = {} },
			{ "saghen/blink.cmp" },
		},

		config = function()
			-- LuaJIT SCREAMS at me regardless of what i do here
			---@diagnostic disable-next-line: deprecated
			table.unpack = table.unpack or unpack

			vim.api.nvim_create_autocmd("LspAttach", {
				group = vim.api.nvim_create_augroup("lsp-attach-main", { clear = true }),
				callback = function(e)
					local keymap = require("config.lsp-keymap")
					local map = function(k, f, d, m)
						m = m or "n"
						vim.keymap.set(m, k, f, { buffer = e.buf, desc = "LSP: " .. d })
					end

					for _, mapping in ipairs(keymap.keys) do
						local k, f, d, m = table.unpack(mapping)
						map(k, f, d, m)
					end

					local client = vim.lsp.get_client_by_id(e.data.client_id)
					if
						client
						and client:supports_method(vim.lsp.protocol.Methods.textDocument_documentHighlight, e.buf)
					then
						local highlight_group = vim.api.nvim_create_augroup("lsp-highlight-group", { clear = false })
						vim.api.nvim_create_autocmd({ "CursorHold", "CursorHoldI" }, {
							buffer = e.buf,
							group = highlight_group,
							callback = vim.lsp.buf.document_highlight,
						})

						vim.api.nvim_create_autocmd({ "CursorMoved", "CursorMovedI" }, {
							buffer = e.buf,
							group = highlight_group,
							callback = vim.lsp.buf.clear_references,
						})

						vim.api.nvim_create_autocmd("LspDetach", {
							group = vim.api.nvim_create_augroup("lsp-detach-group", { clear = true }),
							callback = function(e2)
								vim.lsp.buf.clear_references()
								vim.api.nvim_clear_autocmds({
									group = "lsp-highlight-group",
									buffer = e2.buf,
								})
							end,
						})
					end

					if client and client:supports_method(vim.lsp.protocol.Methods.textDocument_inlayHint, e.buf) then
						map("<leader>th", function()
							vim.lsp.inlay_hint.enable(not vim.lsp.inlay_hint.is_enabled({ bufnr = e.buf }))
						end, "[t]oggle inlay [h]ints")
					end
				end,
			})

			local servers = {
				gopls = {},

				astro = {},
				tailwindcss = {},
				cssls = {},
				r_language_server = {},

				ts_ls = {},
				svelte = {},
				ruff = {},
				clangd = {},
				nixd = {},

				qmlls = {
					cmd = { "qmlls", "-E" },
					filetypes = { "qml", "qmljs" },
					root_markers = { ".qmlls.ini", "shell.qml", ".git" },
				},

				lemminx = {
					settings = {
						xml = {
							format = {
								enabled = true,
								maxLineWidth = 100,
							},
						},
					},
				},
				rust_analyzer = {
					settings = {
						["rust-analyzer"] = {
							check = { command = "clippy" },
						},
					},
				},
				pylsp = {
					settings = {
						pylsp = {
							plugins = {
								pycodestyle = {
									ignore = { "W391" },
									maxLineLength = 80,
								},
							},
						},
					},
				},

				lua_ls = {
					on_init = function(client)
						if client.workspace_folders then
							local path = client.workspace_folders[1].name
							if
								path ~= vim.fn.stdpath("config")
								-- `vim.uv.fs_stat` is allegedly undefined ://
								---@diagnostic disable-next-line: undefined-field
								and (vim.uv.fs_stat(path .. "/.luarc.json") or vim.uv.fs_stat(path .. "/.luarc.jsonc"))
							then
								return
							end
						end

						client.config.settings.Lua = vim.tbl_deep_extend("force", client.config.settings.Lua, {
							runtime = {
								version = "LuaJIT",
								path = {
									"lua/?.lua",
									"lua/?/init.lua",
								},
							},
							workspace = {
								checkThirdParty = false,
								library = {
									vim.env.VIMRUNTIME,
								},
							},
						})
					end,
					settings = {
						Lua = {},
					},
				},
			}

			for name, conf in pairs(servers) do
				vim.lsp.config(name, conf)
				vim.lsp.enable(name)
			end
		end,
	},
}
