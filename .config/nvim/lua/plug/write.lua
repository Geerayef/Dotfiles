local rb = require("clrs.road").base
local i = GRIM.static.icon.ui
return {
  {
    "kristijanhusak/org-lsp",
    build = ":OrgLspBuild",
    cond = vim.g.vscode == nil,
    event = "VeryLazy",
    opts = {
      settings = {
        org_directory = "~/notes",
        org_default_notes_file = "~/notes/inbox.org",
        return_uses_meta_return = true,
        org_global_properties = { Effort_ALL = "0:15 0:30 1:00 2:00 4:00" },
        -- Agenda
        org_agenda_files = (function(l)
          return vim.iter(l):map(function(s) return ("~/notes/%s.org"):format(s) end):totable()
        end)({ "me", "work", "inbox", "journal" }),
        org_agenda_skip_scheduled_if_done = true,
        org_agenda_skip_deadline_if_done = true,
        org_stuck_projects = { "+project+LEVEL=2", { "NEXT" }, {}, "" }, -- tag project headings :project:
        org_agenda_custom_commands = {
          {
            key = "d",
            description = "Daily",
            blocks = {
              {
                type = "agenda",
                settings = {
                  org_agenda_span = "day",
                  org_super_agenda_groups = {
                    { "name", "Meetings (maybe)", "tag", "tentative", "order", 2 },
                    { "name", "Meetings", "tag", "meeting", "order", 1 },
                    { "name", "Schedule", "time-grid", true, "order", 3 },
                    { "name", "Overdue", "scheduled", "past", "order", 0 },
                    { "name", "Overdue", "deadline", "past", "order", 0 },
                    { "name", "Due soon", "deadline", "future", "order", 4 },
                    { "name", "Habits", "habit", true, "order", 5 },
                  },
                },
              },
              {
                type = "todo",
                match = "NEXT|WAIT",
                header = "Committed",
                settings = {
                  org_super_agenda_groups = {
                    { "name", "Waiting", "todo", "WAIT", "order", 9 },
                    { "auto-parent", true },
                  },
                },
              },
            },
          },
          -- Week
          {
            key = "w",
            description = "Week review",
            blocks = {
              {
                type = "agenda",
                settings = {
                  org_agenda_span = "week",
                  org_agenda_start_with_log_mode = true,
                  org_agenda_start_with_clockreport_mode = true,
                },
              },
              {
                type = "tags-todo",
                match = "-someday/TODO",
                header = "Backlog",
                settings = { org_super_agenda_groups = { { "auto-tags", true } } },
              },
              { type = "stuck" },
            },
          },
          -- Done
          {
            key = "D",
            description = "Done (to archive)",
            type = "todo",
            match = "CATEGORY<>'journal'/DONE|CANCELLED",
            settings = { org_agenda_files = { "~/notes/work.org" } },
          },
          -- Review
          {
            key = "r",
            description = "Review",
            blocks = {
              { type = "todo", match = "TODO" },
              { type = "tags", match = "brag" },
            },
          },
          -- Meetings
          { key = "M", description = "Meetings", type = "tags", match = "+meeting+LEVEL=2" },
          -- Brag
          { key = "b", description = "Brag", type = "tags", match = "brag" },
        },
        -- Capture, refile, archive, log, tag
        org_refile_targets = { { files = "agenda", maxlevel = 3 } },
        org_refile_use_outline_path = "file",
        org_refile_allow_creating_parent_nodes = "confirm",
        org_archive_location = "%s_archive::datetree/",
        org_archive_subtree_add_inherited_tags = true,
        org_archive_save_context_info = { "time", "file", "olpath", "category", "todo", "itags" },
        org_log_done = "time",
        org_log_into_drawer = "LOGBOOK",
        -- Project { Kind } Section(inherited) View(view, filter)
        org_tag_alist = [[converse(c) gorl(g) ingestion(i) server(s) ibm
{ feat(f) fix(x) test(t) chore(h) docs(d) refactor(r) perf(p) }
meeting(m) sprint external tentative
brag(b) interrupt someday project]],
        org_capture_templates = {
          -- 1. Inbox; refile later
          {
            key = "i",
            description = "Inbox",
            target = { "file", "" },
            template = "* TODO %?\n%u\n%a",
            empty_lines_before = 1,
          },
          -- 2. Task; into work.org, refile per project
          {
            key = "t",
            description = "Task",
            target = { "file+headline", "work.org", "Backlog" },
            template = "* TODO %^{Task} %^g\n%u\n%?",
            empty_lines_before = 1,
          },
          -- 3. Journal
          {
            key = "j",
            description = "Journal",
            target = { "file+olp+datetree", "journal.org" },
            template = "* %^{Title} %^g\n%?",
            empty_lines_before = 1,
          },
          {
            key = "J",
            description = "Journal (custom date)",
            target = { "file+olp+datetree", "journal.org" },
            template = "* %^{Title} %^g\n%?",
            empty_lines_before = 1,
            time_prompt = true,
          },
          -- 4. Meeting: clocked, tagged, on today's date
          {
            key = "m",
            description = "Meeting",
            target = { "file+olp+datetree", "journal.org" },
            template = "* %^{With} :meeting:\n%t\n%?",
            empty_lines_before = 1,
            clock_in = true,
            clock_resume = true,
          },
          -- 5. Brag doc: weekly tree, quick
          {
            key = "b",
            description = "Brag",
            target = { "file+olp+datetree", "me.org", "Brag" },
            template = "* %^{Win} :brag:\n%u\n%?",
            tree_type = "week",
            empty_lines_before = 1,
          },
          -- 6. Reflection / 1:1 prep
          {
            key = "r",
            description = "Reflection",
            target = { "file+headline", "me.org", "Reflections" },
            template = "* %^{Topic|1:1 prep|Feedback|Career} %u\n%?",
            empty_lines_before = 1,
          },
          -- 7. Note on the running task (whatever you're clocked into)
          {
            key = "c",
            description = "Note on clocked task",
            type = "entry",
            target = { "clock" },
            template = "* %^{Note}\n%u\n%?",
            empty_lines_before = 1,
          },
          -- 8. Distraction/Interruption
          {
            key = "x",
            description = "Interruption",
            target = { "file+olp+datetree", "journal.org" },
            template = "* %^{What} :interrupt:\n%?",
            empty_lines_before = 1,
            clock_in = true,
            clock_resume = true,
          },
        },
        -- Keyword, Journal
        org_todo_keywords = { "TODO(t)", "NEXT(n)", "WAIT(w@/!)", "|", "DONE(d!)", "CANCELLED(c@)" },
        org_todo_keyword_faces = {
          TODO = table.concat({ ":foreground", rb.lotusYellow, ":weight", "bold" }, " "),
          NEXT = table.concat({ ":foreground", rb.cadetGray, ":slant", "italic" }, " "),
          WAIT = table.concat({ ":foreground", rb.rustyRed, ":underline", "on" }, " "),
          MEETING = table.concat({ ":foreground", rb.gunmetal }, " "),
          CANCELLED = table.concat({ ":foreground", rb.mintCream }, " "),
          DONE = table.concat({ ":foreground", rb.emerald }, " "),
        },
        -- Display
        org_startup_folded = "overview",
        org_ellipsis = i.ellipsis,
        org_adapt_indentation = false,
        org_startup_indented = true,
        org_hide_emphasis_markers = true,
        org_cycle_separator_lines = 1,
        -- Calendar, clock, time
        calendar_months = 1,
        calendar_week_start_day = 1,
        org_clock_persist = true,
        org_clock_in_resume = true,
        -- org_clock_in_switch_to_state = "NEXT", -- clocking in = committing
        org_clock_idle_time = 15,
        org_clock_out_remove_zero_time_clocks = true,
        org_clock_out_when_done = true,
        -- Modules
        org_modules = { "org-habit", "ol-man" },
        -- Plugins
        -- Roam
        org_roam_enabled = true,
        org_roam_directory = "~/notes/roam",
        org_roam_dailies_directory = nil,
        org_roam_capture_templates = {
          {
            key = "d",
            description = "default",
            type = "plain",
            target = { "file+head", "${slug}.org", "#+TITLE: ${title}\n" },
            template = "%?",
            unnarrowed = true,
            empty_lines_before = 1,
          },
        },
        org_roam_extract_new_file_path = "${slug}.org",
        -- Super Agenda
        org_super_agenda_mode = true,
        -- Journal
      },
      folding = true,
      replace_syntax = false,
      src_highlight = true,
      conceal = true,
      indent = true,
      virtual_indent = false,
      win_split_mode = "split",
      win_split_size = 0.35,
      calendar_win_mode = "float",
      calendar_border = GRIM.static.border,
      images = { max_height = 20 },
      mappings = {
        org = {
          -- Emphasize
          ["org.emphasize"] = "<leader>oem", -- Insert emphasis markers
          -- Time
          ["org.timestamp.insert"] = "<leader>odti",
          ["org.timestamp.insert.inactive"] = "<leader>odtI",
          ["org.schedule"] = "<leader>odsi", -- Schedule entry
          ["org.deadline"] = "<leader>oddi", -- Set deadline of entry
          -- Heading
          -- ["org.toggle.heading"] = "<leader>o*",
          ["org.insert.heading.after"] = "<leader>ohi",
          ["org.insert.todo.heading.after"] = "<leader>ohti",
          ["org.insert.todo.heading"] = "<leader>ohtI",
          -- Archive
          ["org.archive.subtree"] = "<leader>oa$", -- Archive subtree
          ["org.archive.tag"] = "<leader>oat", -- Toggle ARCHIVE tag
          ["org.archive.sibling"] = "<leader>oa%", -- Archive subtree under its Archive sibling
          -- Drawer
          ["org.drawer.insert"] = "<leader>odi", -- Insert drawer
          -- Link
          ["org.link.insert"] = "<leader>oli",
          ["org.store.link"] = "<leader>ols",
          ["org.link.preview"] = "<leader>olp", -- Preview link images
          -- Cite, footnote
          ["org.cite.insert"] = "<leader>oCi", -- Insert citation or edit at cursor
          ["org.cite.insert.prefix"] = "<leader>oCI", -- Delete citation/reference at cursor or insert with style
          ["org.footnote.action"] = false,
          ["org.footnote.menu"] = "<leader>oF",
          -- Refile
          ["org.refile"] = "<leader>ore", -- Refile the entry
          ["org.refile.copy"] = "<leader>ory", -- Copy the entry to a refile target
          -- Export
          ["org.export.dispatch"] = "<leader>oX", -- Export the file through Emacs
          cycle = "<TAB>",
          global_cycle = "<S-TAB>",
        },
        agenda = { quit = "q" },
      },
    },
  },
  -- {
  --   "nvim-orgmode/orgmode",
  --   cond = vim.g.vscode == nil,
  --   event = "VeryLazy",
  --   ft = "org",
  --   opts = {
  --     org_agenda_files = "~/notes/**/*",
  --     org_default_notes_file = "~/notes/note.org",
  --     mappings = {
  --       org_return_uses_meta_return = true,
  --       org = {
  --         org_time_stamp = { "<leader>odi.", desc = "[o]rg [d]ate [i]nsert [.]" },
  --         org_time_stamp_inactive = { "<leader>odI.", desc = "[o]rg [d]ate insert [I]nactive [.]" },
  --         org_toggle_timestamp_type = { "<leader>odt", desc = "[o]rg [d]ate [t]oggle state" },
  --         org_toggle_heading = { "<leader>o*", desc = "[o]rg [*] heading toggle" },
  --         org_insert_heading_respect_content = { "<leader>ohi", desc = "[o]rg [h]eading [i]nsert" },
  --         org_insert_todo_heading = { "<leader>ohT", desc = "[o]rg [h]eading [T]odo" },
  --         org_insert_todo_heading_respect_content = {
  --           "<leader>oht",
  --           desc = "[o]rg [h]eading [t]odo",
  --         },
  --         org_insert_link = { "<leader>oli", desc = "[o]rg [l]ink [i]nsert" },
  --         org_store_link = { "<leader>ols", desc = "[o]rg [l]ink [s]tore" },
  --       },
  --     },
  --     org_todo_keywords = {
  --       "TODO(t)",
  --       "NEXT",
  --       "WAIT",
  --       "MEETING",
  --       "|",
  --       "CANCELLED",
  --       "DONE",
  --     },
  --     org_todo_keyword_faces = {
  --       TODO = table.concat({ ":foreground", rb.lotusYellow, ":weight", "bold" }, " "),
  --       NEXT = table.concat({ ":foreground", rb.cadetGray, ":slant", "italic" }, " "),
  --       WAIT = table.concat({ ":foreground", rb.rustyRed, ":underline", "on" }, " "),
  --       MEETING = table.concat({ ":foreground", rb.gunmetal }, " "),
  --       CANCELLED = table.concat({ ":foreground", rb.mintCream }, " "),
  --       DONE = table.concat({ ":foreground", rb.emerald }, " "),
  --     },
  --     org_adapt_indentation = false,
  --     org_hide_emphasis_markers = true,
  --     org_ellipsis = i.ellipsis,
  --     org_log_into_drawer = "LOGBOOK",
  --     org_cycle_separator_lines = 1,
  --     org_capture_templates = {
  --       d = {
  --         description = "Daily",
  --         template = "* %<%B %-d, %Y>\n\n** %?",
  --         target = "~/notes/daily/%<%Y-%m-%d>.org",
  --       },
  --       T = "Task",
  --       Tf = {
  --         description = "Task: feature",
  --         template = "* %^{Title}\n\t%u\n\t%?\n\n** TODO [/]\n\t- [ ] \n\n** Deliverables",
  --         target = "~/notes/task/Phoenix.%<%Y.%m.%d>_feat_%^{File:Name}.org",
  --       },
  --       Tt = {
  --         description = "Task: test",
  --         template = "* %^{Title}\n\t%u\n\t%?\n\n** TODO [/]\n\t- [ ] \n\n** Deliverables",
  --         target = "~/notes/task/Phoenix.%<%Y.%m.%d>_test_%^{File:Name}.org",
  --       },
  --       Tx = {
  --         description = "Task: fix",
  --         template = "* %^{Title}\n\t%u\n\t%?\n\n** TODO [/]\n\t- [ ] \n\n** Deliverables",
  --         target = "~/notes/task/Phoenix.%<%Y.%m.%d>_fix_%^{File:Name}.org",
  --       },
  --       Tc = {
  --         description = "Task: chore",
  --         template = "* %^{Title}\n\t%u\n\t%?\n\n** TODO [/]\n\t- [ ] \n\n** Deliverables",
  --         target = "~/notes/task/Phoenix.%<%Y.%m.%d>_chore_%^{File:Name}.org",
  --       },
  --     },
  --   },
  -- },
  {
    "MeanderingProgrammer/render-markdown.nvim",
    cond = vim.g.vscode == nil,
    ft = { "markdown", "codecompanion", "Avante" },
    opts = {
      file_types = { "markdown", "Avante" },
      preset = "none",
      completions = { lsp = { enabled = true }, blink = { enabled = true } },
      render_modes = true,
      bullet = { icons = { i.dot }, right_pad = 1 },
      checkbox = {
        custom = {
          working = { raw = "[>]", rendered = i.angle_right_l .. " " },
          important = { raw = "[!]", rendered = i.exclamation .. " " },
        },
      },
      yaml = { enabled = true, render_modes = true },
    },
  },
  {
    "hedyhli/markdown-toc.nvim",
    cond = vim.g.vscode == nil,
    cmd = "Mtoc",
    opts = {
      toc_list = { markers = "-" },
      fences = { start_text = "TOC start", end_text = "TOC end" },
    },
  },
  -- {
  --   "lervag/vimtex",
  --   dependencies = { "micangl/cmp-vimtex" },
  --   ft = { "tex" },
  --   config = function()
  --     -- how to read tex files
  --     vim.g["tex_flavor"] = "latex"
  --     -- turn off enumerate indent
  --     vim.g["tex_indent_items"] = 0
  --     -- turn off brace indent
  --     vim.g["tex_indent_brace"] = 0
  --     -- main variant with xdotool (requires X11; not compatible with wayland)
  --     -- vim.g['vimtex_view_method'] = 'zathura'
  --     -- for variant without xdotool to avoid errors in wayland
  --     vim.g["vimtex_view_method"] = "zathura_simple"
  --     -- suppress error reporting on save and build
  --     vim.g["vimtex_quickfix_mode"] = 0
  --     -- Ignore mappings
  --     vim.g["vimtex_mappings_enabled"] = 0
  --     -- Auto Indent
  --     vim.g["vimtex_indent_enabled"] = 0
  --     -- Syntax highlighting
  --     vim.g["vimtex_syntax_enabled"] = 1
  --     -- external PDF viewer run from vimtex menu command
  --     vim.g["vimtex_context_pdf_viewer"] = "zathura"
  --     vim.g["vimtex_log_ignore"] = {
  --       "Underfull",
  --       "Overfull",
  --       "specifier changed to",
  --       "Token not allowed in a PDF string",
  --     }
  --   end,
  -- },
}
