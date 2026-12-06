require("obsidian").setup({
  workspaces = {
    {
      name = "main",
      path = vim.env.MY_OBSIDIAN,
    },
  },
  notes_subdir = "Zettelkasten/Notes",
  legacy_commands = false,
  frontmatter = { enable = false },
  ui = { enable = false },
  templates = {
    folder = "Zettelkasten/Templates",
    date_format = "YYYY-MM-DD",
    time_format = "HH:mm",
  },
  attachments = {
    folder = "Zettelkasten/Files",
  },
})

require("which-key").add({
  { "<leader>ao",  group = "obsidian" },
  { "<leader>aoS", "<cmd>Obsidian search<CR>",       desc = "search text in notes" },
  { "<leader>aob", "<cmd>Obsidian backlinks<CR>",    desc = "backlinks" },
  { "<leader>aof", "<cmd>Obsidian follow_link<CR>",  desc = "follow link" },
  { "<leader>aol", "<cmd>Obsidian link_new<CR>",     desc = "create a new link" },
  { "<leader>aon", "<cmd>Obsidian new<CR>",          desc = "new note" },
  { "<leader>aos", "<cmd>Obsidian quick_switch<CR>", desc = "search note name and open" },
  { "<leader>aot", "<cmd>Obsidian template<CR>",     desc = "add template" },
})
