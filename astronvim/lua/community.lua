-- AstroCommunity: import any community modules here
-- We import this file in `lazy_setup.lua` before the `plugins/` folder.
-- This guarantees that the specs are processed before any user plugins.

---@type LazySpec
local specs = {
  "AstroNvim/astrocommunity",
  { import = "astrocommunity.pack.lua" },
  -- AI
  { import = "astrocommunity.ai.sidekick-nvim" },
  -- { import = "astrocommunity.completion.copilot-lua-cmp" },
  -- { import = "astrocommunity.completion.avante-nvim" },

  -- Languages
  { import = "astrocommunity.pack.lua" },
  { import = "astrocommunity.pack.bash" },
  { import = "astrocommunity.pack.nix" },
  { import = "astrocommunity.pack.typescript" },
  { import = "astrocommunity.pack.php" },
  { import = "astrocommunity.pack.kotlin" },
  -- { import = "astrocommunity.programming-language-support.csv-vim" },

  -- Lint & Test
  { import = "astrocommunity.pack.eslint" },
  { import = "astrocommunity.test.vim-test" },
  { import = "astrocommunity.diagnostics.tiny-inline-diagnostic-nvim" },
  -- { import = "astrocommunity.pack.prettier" },

  -- Utility
  { import = "astrocommunity.file-explorer.yazi-nvim" },
  { import = "astrocommunity.motion.nvim-surround" },
  { import = "astrocommunity.scrolling.mini-animate" },
  { import = "astrocommunity.git.gitlinker-nvim" },
  { import = "astrocommunity.bars-and-lines.vim-illuminate" },
  { import = "astrocommunity.bars-and-lines.dropbar-nvim" },
  -- { import = "astrocommunity.utility.noice-nvim" },
  -- { import = "astrocommunity.scrolling.satellite-nvim" },
  -- { import = "astrocommunity.editing-support.nvim-treesitter-context" },
}

local copilot_disabled_file = vim.fn.stdpath "config" .. "/lua/plugins/.copilot-disabled"
if vim.fn.filereadable(copilot_disabled_file) == 0 then
  table.insert(specs, 3, { import = "astrocommunity.completion.copilot-vim" })
end

return specs
