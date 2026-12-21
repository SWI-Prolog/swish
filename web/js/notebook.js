/*  Part of SWISH

    Author:        Jan Wielemaker
    E-mail:        J.Wielemaker@cs.vu.nl
    WWW:           http://www.swi-prolog.org
    Copyright (C): 2015-2024, VU University Amsterdam
			      CWI Amsterdam
			      SWI-Prolog Solutions b.v.
    All rights reserved.

    Redistribution and use in source and binary forms, with or without
    modification, are permitted provided that the following conditions
    are met:

    1. Redistributions of source code must retain the above copyright
       notice, this list of conditions and the following disclaimer.

    2. Redistributions in binary form must reproduce the above copyright
       notice, this list of conditions and the following disclaimer in
       the documentation and/or other materials provided with the
       distribution.

    THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS
    "AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT
    LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS
    FOR A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE
    COPYRIGHT OWNER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT,
    INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING,
    BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES;
    LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER
    CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT
    LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN
    ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE
    POSSIBILITY OF SUCH DAMAGE.
*/

/**
 * @fileOverview
 * Manage the cell structure of a notebook modelled after IPython
 * NoteBook.  The nodebook consists of a toolbar with a series of
 * buttons and manages a list of cells.  The file defines two plugins
 * `notebook`, implementing the overall notebook and `nbCell`,
 * implementing a single cell.
 *
 * @version 0.2.0
 * @author Jan Wielemaker, J.Wielemaker@vu.nl
 */

define([ "jquery", "config", "tabbed", "form",
	 "preferences", "modal", "prolog", "links", "utils",
	 "cm/lib/codemirror", "backend",
	 "editor", "laconic", "runner", "storage", "sha1",
	 "printThis"
       ],
       function($, config, tabbed, form, preferences, modal, prolog, links,
		utils, CodeMirror, backend) {

var cellTypes = {
  "program":  { label:"Program",  prefix:"p"   },
  "query":    { label:"Query",    prefix:"q"   },
  "markdown": { label:"Markdown", prefix:"md"  },
  "html":     { label:"HTML",     prefix:"htm" }
};

/* Support ```eval using Prolog mode */
CodeMirror.modes.eval = CodeMirror.modes.prolog;

(function($) {
  var pluginName = 'notebook';
  var clipboard = null;

  /** @lends $.fn.notebook */
  var methods = {
    /**
     * Initialize a Prolog Notebook.
     * @param {Object} options
     * @param {String} [options.value] provides the initial content
     * @param {Boolean} [options.fullscreen] open notebook in fullscreen
     * mode.
     */
    _init: function(options) {
      options = options||{};
      return this.each(function() {
	var elem = $(this);
	var storage = {};		/* storage info */
	var data = {};			/* private data */
	var toolbar, content;

	elem.addClass("notebook");
	elem.addClass("swish-event-receiver");

	function notebookMenu() {
	  var icon = $.el.span({class:"glyphicon glyphicon-menu-hamburger"});
	  var menu = form.widgets.dropdownButton(
	    icon,
	    { divClass:"notebook-menu btn-transparent",
	      ulClass:"pull-right",
	      client:elem,
	      actions:
	      { "Delete cell":     function() { this.notebook('delete'); },
		"Copy cell":       function() { this.notebook('copy'); },
		"Paste cell":      function() { this.notebook('paste'); },
		"Move cell up":    function() { this.notebook('up'); },
		"Move cell down":  function() { this.notebook('down'); },
		"Insert cell":     function() { this.notebook('insertBelow'); },
		"--":		   "Overall options",
		"Table of Contents": function() { this.notebook('showTOC'); },
		"Clear all":       function() { this.notebook('clear_all'); },
		"Play":            function() { this.notebook('run_all'); },
		"Settings":        function() { this.notebook('settings'); },
		"---":		   "Notebook actions",
		"Exit fullscreen": function() { this.notebook('fullscreen',false)}
	      }
	    });

	  return menu;
	}

	elem.append(toolbar = $.el.div(
            {class:"nb-toolbar"},
	    glyphButton("trash", "delete", "Delete cell", "warning"),
	    sep(),
	    glyphButton("copy", "copy", "Copy cell", "default"),
	    glyphButton("paste", "paste", "Paste cell below", "default"),
	    sep(),
	    glyphButton("chevron-up", "up", "Move cell up", "default"),
	    glyphButton("chevron-down", "down", "Move cell down", "default"),
	    sep(),
	    glyphButton("plus", "insertBelow", "Insert cell below", "primary"),
	    sep(),
	    glyphButton("erase", "clear_all", "Clear all query output", "warning"),
	    glyphButton("play", "run_all", "Run all queries", "primary"),
	    glyphButton("list", "showTOC", "Table of Contents", "default"),
	    glyphButton("wrench", "settings", "Settings", "default"),
	    glyphButton("fullscreen", "fullscreen", "Full screen", "default")
	    ));
	elem.append(notebookMenu());
	elem.append($.el.div({class:"nb-view", tabIndex:"-1"},
			     content=$.el.div({class:"nb-content"}),
			     $.el.div({class:"nb-bottom"})));

	$(toolbar).on("click", "a.btn", function(ev) {
	  var action = $(ev.target).closest("a").data("action");
	  elem.notebook(action);
	  ev.preventDefault();
	  return false;
	});

	$(content).on("click", ".nb-cell-buttons a.btn", function(ev) {
	  var a    = $(ev.target).closest("a");
	  var cell = a.closest(".nb-cell");

	  var action = a.data("action");
	  cell.nbCell(action);
	  ev.preventDefault();
	  return false;
	});

	$(content).on("mouseenter mouseleave", ".nb-menu-sense", function(ev) {
	  var mdiv = $(ev.target).closest(".nb-menu");

	  if ( ev.type == "mouseenter" ) {
	    var select = cell_type_select_div();

	    mdiv.find(".nb-menu-line").css("background-color", "var(--sw-border-heavy, #333)");

	    function removeSelector() {
	      select.remove();
	      mdiv.find(".nb-menu-line").css("background-color", "");
	      data.menu_state = "idle";
	    }

	    select.hide();
	    mdiv.append(select);
	    data.menu_state = "waiting";
	    setTimeout(function() {
	      if ( mdiv.find(":hover").length > 0 ) {
		data.menu_state = "showing";
		select.on("mouseleave", removeSelector);
		select.fadeIn(400);
	      } else {
		removeSelector();
	      }
	    }, 250);
	  } else {
	    if ( data.menu_state != "showing" )
	      mdiv.find(".nb-menu-line").css("background-color", "");
	  }
	});

	$(content).on("click", ".nb-menu .btn", function(ev) {
	  ev.preventDefault();
	  var type = $(ev.target).data('type');
	  var mdiv = $(ev.target).closest(".nb-menu");
	  var nb   = mdiv.closest(".notebook");
	  var cell = $.el.div({class:"nb-cell"});

	  if ( mdiv.parent().hasClass("nb-placeholder") ) {
	    nb.find(".nb-content").empty().append(cell);
	  } else {
	    mdiv.find(".nb-type-select").remove();
	    mdiv.after(cell);
	  }
	  $(cell).nbCell({type: type});
	  nb.notebook('organize');
	  nb.notebook('active', $(cell), true);

	  return false;
	});

	elem.focusin(function(ev) {
	  var cell = $(ev.target).closest(".nb-cell");
	  if ( cell.length > 0 ) {
	    elem.notebook('active', cell);
	  } else if ( $(ev.target).closest(".nb-view").length > 0 )
	  { elem.find(".nb-content").children(".nb-cell.active")
				    .nbCell('active', false);
	  }
	});
	elem.focusout(function(ev) {
	  if ( $(ev.target).closest(".notebook")[0] != elem[0] ) {
	    elem.find(".nb-content").children(".nb-cell.active")
				    .nbCell('active', false);
	  }
	});

	/* Activate the active source or first source.  If the active
	 * cell is a query, we could activate the source of the query?
	 */
	elem.on("activate-tab", function(ev) {
	  if ( ev.target == elem[0] ) {
	    var eds = elem.find(".nb-content")
                          .children(".nb-cell.program");
	    var aeds = eds.filter(".active");
	    var nc = aeds[0]||eds[0];

	    if ( nc ) {
	      $(nc).find(".prolog-editor").prologEditor('makeCurrent');
	    }
	    ev.stopPropagation();
	  }
	});

	/* monitor output on runners */
	elem.on("scroll-to-bottom", function(ev, arg) {
	  if ( arg != true ) {
	    $(ev.target).closest(".nb-cell").nbCell('ensure_in_view', 'bottom');
	  }
	});

	elem.data(pluginName, data);	/* store with element */

					/* restore content */
	var content = elem.find(".notebook-data");
	if ( options.value ) {
	  elem.notebook('value', options.value);
	} else if ( content.length > 0 ) {
	  function copyData(name) {
	    var value = content.data(name);
	    if ( value ) {
	      storage[name] = value;
	    }
	  }

	  copyData("file");
	  copyData("url");
	  copyData("title");
	  copyData("meta");
	  copyData("st_type");
	  copyData("chats");

	  var docid      = elem.storage('docid', undefined, storage);
	  var fullscreen = preferences.getDocVal(
					   docid, 'fullscreen',
					   config.swish.notebook.fullscreen);

	  elem.notebook('value', content.text(),
			{ fullscreen: fullscreen
			});
	  content.remove();
	} else {
	  elem.notebook('placeHolder');
	}

	elem.notebook('setupStorage', storage);
	elem.on("data-is-clean", function(ev, clean) {
	  if ( $(ev.target).hasClass("prolog-editor") )
	  { elem.notebook('checkModified');
	    ev.stopPropagation();
	    return false;
	  }
	});
	elem.on("fullscreen", function(ev, val) {
	  preferences.setDocVal(docid, 'fullscreen', val);
	});
	elem.on("print", function(ev) {
	  if ( $(ev.target).hasClass("notebook") &&
	       $(ev.target).is(":visible") )
	    elem.notebook('print');
	  ev.stopPropagation();
	});
      }); /* end .each() */
    },

		 /*******************************
		 *	  BUTTON ACTIONS	*
		 *******************************/

    delete: function(cell) {
      cell = cell||currentCell(this);
      if ( cell ) {
	this.notebook('active',
		      cell.nbCell('next')||cell.nbCell('prev'));
	cell.nbCell('close');
	this.notebook('updatePlaceHolder');
      }
      this.notebook('checkModified');
      return this;
    },

    copy: function(cell) {
      cell = cell||currentCell(this);
      if ( cell ) {
	var dom = $.el.div({class:"notebook"});
	$(dom).append($(cell).nbCell('saveDOM'));
	$(dom).find(".nb-cell").removeAttr("name");
	clipboard = stringifyNotebookDOM(dom);
      }
    },

    paste: function(text) {
      var nb = this;

      text = text||clipboard;
      if ( text ) {
	var dom = $.el.div();

	$(dom).html(text);
	var cells = $(dom).find(".nb-cell");
	if ( cells.length > 0 ) {
	  $(dom).find(".nb-cell").each(function() {
	    nb.notebook('insert', {
	      where: "below",
	      restore: $(this)
	    });
	  });
	  return this;
	} else {
	  modal.alert("Not a SWISH notebook");
	}
      } else {
	modal.alert("Clipboard is empty");
      }
    },

    up: function(cell) {
      cell = cell||currentCell(this);
      if ( cell ) {
	cell.insertBefore(cell.nbCell('prev'));
	this.notebook('checkModified');
      }
      return this;
    },

    down: function(cell) {
      cell = cell||currentCell(this);
      if ( cell ) {
	cell.insertAfter(cell. nbCell('next'));
	this.notebook('checkModified');
      }
      return this;
    },

    insertAbove: function() {
      return this.notebook('insert', { where:"above" });
    },

    insertBelow: function() {
      if ( this.notebook('insert', {where:"below", if_visible:true}) == false ) {
	modal.alert("<p>New cell would appear outside the visible area of the " +
		    "notebook." +
		    "<p>Please select the cell below which you want the "+
		    "new cell to appear or scroll to the bottom of the " +
		    "notebook.");
      }

      return this;
    },

    getSettings: function() {
      var settings = { open_fullscreen:	this.hasClass('open-fullscreen'),
		       hide_navbar:     this.hasClass('hide-navbar')
		     };

      return settings;
    },

    settings: function() {
      var that = this;
      var current = this[pluginName]('getSettings');

      function notebookSettingsBody() {
	this.append($.el.form(
          { class:"form-horizontal"
	  },
	  form.fields.checkboxes(
		[ { name: "open_fullscreen",
		    label: "open in fullscreen mode",
		    value: current.open_fullscreen,
		    title: "Open in fullscreen mode"
		  }
		], {col:3, label:"Initial view"}),
	  form.fields.checkboxes(
		[ { name: "hide_navbar",
		    label: "hide navigation bar",
		    value: current.hide_navbar,
		    title: "Hide navigation bar"
		  }
		], {col:3, label:"Full screen options"}),
	  form.fields.buttons(
	  { label: "Apply",
	    offset: 3,
	    action: function(ev, values) {
	      function update(field, cls) {
		if ( values[field] != current[field] ) {
		  if ( values[field] )
		    that.addClass(cls);
		  else
		    that.removeClass(cls);
		}
	      }

	      update("hide_navbar",     "hide-navbar");
	      update("open_fullscreen", "open-fullscreen");

	      that.notebook('checkModified');
	    }
	  })));
      }

      form.showDialog({ title: "Set options for notebook",
                        body: notebookSettingsBody
                      });
    },

    run: function(cell) {
      cell = cell||currentCell(this);
      if ( cell )
	cell.nbCell("run");
    },

    /**
     * Set the notebook in fullscreen mode.
     * @arg {Boolean} [val] if `true` or the notebook has the class
     * `fullscreen`, go to fullscreen mode.
     * @arg {Boolean} [hide_navbar] if `val = true` and this parameter
     * is true, also hide the SWISH navigation bar.
     */
    fullscreen: function(val, hide_navbar) {
      if ( val == undefined )		/* default: toggle */
	val = !this.hasClass("fullscreen");
      if ( hide_navbar == undefined )
	hide_navbar = this.hasClass("hide-navbar");

      if ( val ) {
	var chat_container = this.closest(".chat-container");
	var node = chat_container.length == 1 ? chat_container : this;
	$("body.swish").swish('fullscreen', node, this, hide_navbar);
      } else {
	$("body.swish").swish('exitFullscreen');
      }

      return this;
    },

    showTOC: function() {
      var elem = this;
      var toc = [];
      var idCounter = 0;

      elem.find(".nb-cell.markdown").each(function() {
        var cell = $(this);
        cell.find("h1,h2,h3,h4,h5,h6").each(function() {
          var header = $(this);
          var id = header.attr('id');
          if ( !id ) {
            id = "toc-header-" + (idCounter++);
            header.attr('id', id);
          }
          toc.push({
            level: parseInt(this.tagName.substring(1)),
            text: header.text(),
            id: id,
            element: header
          });
        });
      });

      function tocBody() {
        var body = this;
        if (toc.length === 0) {
          body.append($.el.p("No headers found in the notebook."));
          return;
        }

        var ul = $.el.ul({class: "toc-list", style:"list-style-type: none; padding-left: 0;"});
        toc.forEach(function(entry) {
          var a = $.el.a({href: "#" + entry.id}, entry.text);
          var li = $.el.li({
            class: "toc-level-" + entry.level,
            style: "margin-left: " + (entry.level - 1) * 1.5 + "em;"}, a);

          $(a).on('click', function(ev) {
            ev.preventDefault();
	    ev.stopPropagation();
            var target = entry.element;
            target[0].scrollIntoView({behavior: "smooth"});
            body.closest(".modal").modal('hide');
          });
          $(ul).append(li);
        });
        body.append(ul);
      }

      form.showDialog({
        title: "Table of Contents",
        body: tocBody
      });
    },

    cellType: function(cell, type) {
      cell = cell||currentCell(this);
      if ( cell )
	cell.nbCell('type', type);
    },

		 /*******************************
		 *	      SELECTION		*
		 *******************************/

    getSelection: function() {
      return this.notebook('assignCellNames')
                 .find(".prolog-editor")
		 .prologEditor('getSelection');
    },

    restoreSelection: function(sel) {
      return this.notebook('assignCellNames')
                 .find(".prolog-editor")
		 .prologEditor('restoreSelection', sel);
    },


		 /*******************************
		 *	    CLEAN/DIRTY		*
		 *******************************/

    checkModified: function() {
      return this.each(function() {
	var nb = $(this);
	var store = nb.data("storage");
	var clean = store.cleanGeneration == nb.notebook('changeGen');

	nb.notebook('markClean', clean);
	nb.notebook('organize');
      });
    },

    /**
     * Called if the notebook changes from clean to dirty or visa versa.
     * This triggers `data-is-clean`, which is trapped by the tab to
     * indicate the changed state of the editor.
     */
    markClean: function(clean) {
      return this.each(function() {
	var nb = $(this);
	var data = nb.data(pluginName);

	if ( data.clean_signalled != clean )
	{ data.clean_signalled = clean;
	  nb.trigger("data-is-clean", clean);
	}

	if ( clean ) {
	  nb.find(".prolog-editor").prologEditor('setIsClean');
	}
      });
    },

		 /*******************************
		 *	      PRINT		*
		 *******************************/

    /**
     * Print the content of the notebook through printThis().  Requires
     * additional media rules to improve the styling.
     */
    print: function() {
      var elem = $(this);

      elem.find(".nb-content").printThis({
        // debug: true,
	printDelay: 2000
      });

      return this;
    },


		 /*******************************
		 *	 CELL MANAGEMENT	*
		 *******************************/

    /**
     * @param {jQuery} cell is the cell that must be activated
     * @param {Boolean} [focus] if `true`, give the cell the focus
     */
    active: function(cell, focus) {
      if ( cell ) {
	var current = this.find(".nb-content .nb-cell.active");

	function removeNotForQuery(elem) {
	  elem.find(".nb-content .nb-cell.not-for-query")
	      .removeClass("not-for-query");
	  elem.find(".nb-content .nb-cell.for-query")
	      .removeClass("for-query");
	}

	if ( cell.length == 1 )
	{ if ( !(current.length == 1 && cell[0] == current[0]) ) {
	    removeNotForQuery(this);
	    current.nbCell('active', false);
	    cell.nbCell('active', true);
	    if ( focus ) {
	      var editors = cell.find(".prolog-editor");

	      if ( editors.length > 0 )
		editors.prologEditor('focus');
	      else
		cell.focus();
	    }
	  }
	} else
	{ removeNotForQuery(this);
	  current.nbCell('active', false);
	}
      }
    },

    /**
     * Insert a new cell
     * @param {Object} [options]
     * @param {String} [options.where] defines where the cell is
     * inserted relative to the cell with the current focus.
     * @param {jQuery} [options.restore] If provided, it must contains
     * a save/restore node that will be used to fill the new cell.
     * @param {Bool}   [options.if_visible]  If `true`, only insert is
     * the insertion point is visible.
     */
    insert: function(options) {
      options   = options||{};
      var relto = currentCell(this);
      var cell  = options.cell || $.el.div({class:"nb-cell"});
      var view  = this.find(".nb-view")
      var viewrect;

      if ( options.if_visible ) {
	if ( view.find(".nb-content > div.nb-cell").length > 0 )
	  viewrect = view[0].getBoundingClientRect();
      }

      if ( relto ) {
	if ( options.where == 'above' ) {
	  if ( viewrect ) {
	    var seltop = relto[0].getBoundingClientRect().top;
	    if ( seltop < viewrect.top )
	      return false;
	  }
	  $(cell).insertBefore(relto);
	} else {
	  if ( viewrect ) {
	    var selbottom = relto[0].getBoundingClientRect().bottom;

	    if ( selbottom > viewrect.bottom - 20 )
	      return false;
	  }
	  $(cell).insertAfter(relto);
	}
      } else {
	var content = this.find(".nb-content");

	if ( viewrect ) {
	  var cbottom = content[0].getBoundingClientRect().bottom;

	  if ( cbottom > viewrect.bottom - 20 )
	    return false;
	}
	content.append(cell);
      }

      if ( !options.cell ) {
	$(cell).nbCell(options.restore);
      }
      $(cell).nbCell('assignName');
      this.notebook('updatePlaceHolder');
      this.notebook('active', $(cell));
      this.notebook('checkModified');

      return this;
    },

    /**
     * Organize the notebook.  This maintains the section hierarchy
     * and places a hover menu to insert a new cell
     */
    organize: function() {
      var notebook = this;
      var content  = this.find(".nb-content");
      var cells    = content.children(".nb-cell");

      // ensure there is a menu before and after each cell
      cells.each(function() {
	var cell = $(this);

	if ( !cell.prev().hasClass("nb-menu") )
	  cell.before(notebook_menu());
	if ( !cell.next().hasClass("nb-menu") )
	  cell.after(notebook_menu());
      });

      // remove duplicate menus
      content.children(".nb-menu").each(function() {
	var menu = $(this);
	if ( menu.next().hasClass("nb-menu") )
	  menu.remove();
      });
    },

		 /*******************************
		 *	   SAVE/RESTORE		*
		 *******************************/

    /**
     * Setup connection to the storage manager.
     */
    setupStorage: function(storage) {
      var notebook = this;

      storage = $.extend(storage, {
        getValue: function() {
	  return notebook.notebook('value');
	},
	setValue: function(source) {
	  return notebook.notebook('setSource', source);
	},
	changeGen: function() {
	  return notebook.notebook('changeGen');
	},
	isClean: function(gen) {
	  var cgen = notebook.notebook('changeGen');
	  return gen == cgen;
	},
	markClean: function(clean) {
	  notebook.notebook('markClean', clean);
	},
	cleanGeneration: this.notebook('changeGen'),
	cleanData:       this.notebook('value'),
	cleanCheckpoint: "load",
	typeName:	 "notebook"
      });

      return this.storage(storage);
    },

    /**
     * Set the source
     */
    setSource: function(source) {
      if ( typeof(source) == "string" )
	source = {data:source};

      this.notebook('value', source.data);
    },

    /**
     * Set or get the state of this notebook as a string.
     * @param {Object} options
     * @param {Boolean} [options.skipEmpty=false] if `true`, do not save
     *			empty cells.
     * @param {Boolean} [options.fullscreen] if `true', go fullscreen.
     * Default is `true` if the toplevel `div.notebook` has a class
     * `fullscreen`.
     * @param [String] val is an HTML string that represents
     * the notebook state.
     */
    value: function(val, options) {
      options = options||{};

      if ( val == undefined ) {
	var classes = this[pluginName]('getClasses');
	classes.unshift("notebook");
	var dom = $.el.div({class: classes.join(" ")});

	this.notebook('assignCellNames', false);
	this.find(".nb-cell").each(function() {
	  cell = $(this);
	  if ( !(options.skipEmpty && cell.nbCell('isEmpty')) )
	    $(dom).append(cell.nbCell('saveDOM'));
	});

	return stringifyNotebookDOM(dom);
      } else {
	var notebook = this;
	var content  = this.find(".nb-content");
	var dom = $.el.div();
	var isnew = content.children(".nb-cell").length == 0;

	content.html("");
	dom.innerHTML = val;		/* do not execute scripts */
	var outer_div = $(dom).find("div.notebook");

	this.removeClass("fullscreen hide-navbar");
	if ( outer_div.hasClass("open-fullscreen") ) {
	  options.fullscreen = true;
	  this.addClass("open-fullscreen");
	} else if ( outer_div.hasClass("fullscreen") ) {
	  options.fullscreen = true;
	  this.removeClass("fullscreen");
	}
	if ( outer_div.hasClass("hide-navbar") )
	{ options.hide_navbar = true;
	  this.addClass("hide-navbar");
	}

	if ( isnew && options.fullscreen ) {
	  this.notebook('fullscreen', true, options.hide_navbar);
	}

	$(dom).find(".nb-cell").each(function() {
	  var cell = $.el.div({class:"nb-cell"});
	  content.append(cell);
	  $(cell).nbCell($(this));
	});

	if ( confirmOnload(this) ) {
	  this.find(".nb-cell").nbCell('onload');
	  this.notebook('run_all', 'onload');
	}
	this.notebook('updatePlaceHolder');
	this.notebook('assignCellNames', false);
	this.notebook('organize');
      }
    },

    /**
     * @return {Array} of class names that are preserved.
     */
    getClasses: function() {
      var found = this.attr("class").split(" ");
      var classes = [];
      var allowed = ["open-fullscreen", "hide-navbar"];

      for(var i=0; i<found.length; i++) {
	if ( allowed.indexOf(found[i]) >= 0 )
	  classes.push(found[i]);
      }

      return classes.sort();
    },

    /**
     * Compute a state fingerprint for the entire notebook
     * @return {String} SHA1 fingerprint
     */
    changeGen: function() {
      var list = this[pluginName]('getClasses');
      this.find(".nb-cell").each(function() {
	var cg = $(this).nbCell('changeGen');
	list.push(cg);
      });
      return sha1(list.join());
    },

    /**
     * Assign names to all cells.  This is normally done as the
     * notebook is created, but needs to be done for old notebooks
     * if functions are used that require named cells.  Calling this
     * method has no effect if all cells already have a name.
     */
    assignCellNames: function(check) {
      this.find(".nb-cell").nbCell('assignName');
      if ( check != false )
	this.notebook('checkModified');
      return this;
    },


		 /*******************************
		 *	       HELP		*
		 *******************************/

    updatePlaceHolder: function() {
      if ( this.find(".nb-content").find(".nb-cell").length == 0 )
	this.notebook('placeHolder');
      else
	this.find(".nb-placeholder").remove();
    },

    placeHolder: function() {
      var menu	      = notebook_menu();
      var select      = cell_type_select_div();
      var placeholder = $.el.div({class:"nb-placeholder"});
      var a;

      $(menu).append(select);
      placeholder.append(
	menu,
	$.el.div({class:"nb-help"},
		 "New here?  See the notebook ",
		 a=$.el.a("help page"),
		 "."));
      $(a).on("click", function() {
	$(".swish-event-receiver").trigger("help", {file:"notebook.html"});
      });
      this.find(".nb-content").append(placeholder);

      return this;
    },

    /**
     * Run the notebook
     */
    run_all: function(why) {
      var queries = [];

      why = why||'all';

      this.notebook('clear_all');

      this.find(".nb-cell.query").each(function() {
	if ( why == 'all' || $(this).data('run') == why )
	  queries.push(this);
      });

      function cont(pengine) {
	switch(pengine.state) {
	  case 'error':
	  case 'aborted':
	    return false;
	}

	return true;
      }

      if ( queries.length > 0 ) {
	queries.current = 0;
	var complete = function(pengine) {
	  if ( cont(pengine) &&
	       ++queries.current < queries.length ) {
	    $(queries[queries.current]).nbCell('run', {
	      complete: complete
	    })
	  }
	};

	$(queries[0]).nbCell('run', {
	  complete: complete
	});
      }
    },

    /**
     * Erase all query output, killing possibly running queries
     */
    clear_all: function() {
      this.find(".prolog-runner").prologRunner('close');
    }
  }; // methods

  // <private functions>

  /**
   * @returns {Object|null} cell that is focussed and inside our
   * notebook.
   * @param {Object} nb is the notebook
   */
  function currentCell(nb) {
    var active = $(nb).find(".nb-cell.active");

    if ( active.length == 1 )
      return active.first();

    return null;
  }

  function stringifyNotebookDOM(dom) {
    /*
     * Attributes from .html() are not ordered.  We need a canonical
     * representation and therefore we need to reorder the HTML
     * attributes and map the attribute names to lower case.
     */
    function orderAttrs(s) {
      attrs = s.match(/[-a-z]+="[^"]*"/g);
      if ( attrs ) {
	var start = s.match(/^<[a-z]* /);
	for(var i=0; i<attrs.length; i++) {
	  var l = attrs[i].split(/=(.*)/);
	  attrs[i] = l[0].toLowerCase()+"="+l[1];
	}
	return start[0]+attrs.sort().join(" ")+">";
      } else
	return s;
    }

    var html = $($.el.div(dom)).html();
    var nest = [];
    return html.replace(/(<div [^>]*>|<\/div>)/g, function(t) {
      var is_cell;
      if ( t == "</div>" ) {
	is_cell = nest.pop();
	return is_cell ? "\n"+t+"\n" : t;
      } else {
	is_cell = (t.match(/(nb-cell|notebook)/) != null);
	nest.push(is_cell);
	return is_cell ? "\n"+orderAttrs(t)+"\n" : t;
      }
    }).slice(1);
  }

  tabbed.tabTypes.notebook = {
    dataType: "swinb",
    typeName: "notebook",
    label: "Notebook",
    contentType: "text/x-prolog-notebook",
    order: 200,
    create: function(dom, options) {
      $(dom).notebook(options);
    }
  };

  /**
   * <Class description>
   *
   * @class notebook
   * @tutorial jquery-doc
   * @memberOf $.fn
   * @param {String|Object} [method] Either a method name or the jQuery
   * plugin initialization object.
   * @param [...] Zero or more arguments passed to the jQuery `method`
   */

  $.fn.notebook = function(method) {
    if ( methods[method] ) {
      return methods[method]
	.apply(this, Array.prototype.slice.call(arguments, 1));
    } else if ( typeof method === 'object' || !method ) {
      return methods._init.apply(this, arguments);
    } else {
      $.error('Method ' + method + ' does not exist on jQuery.' + pluginName);
    }
  };

		 /*******************************
		 *	       ONLOAD		*
		 *******************************/

/**
 * Users with unrestricted (non-sandboxed) access run scripts and
 * queries in a notebook with their permissions.  Before running the
 * scripts in HTML cells and the queries marked "run on page load" we
 * ask such users for permission.
 *
 * @param {jQuery} nb is the notebook
 * @return {Boolean} `true` if the onload actions may be executed
 */
  function confirmOnload(nb) {
    var option = (window.swish && window.swish.option)||{};

    if ( !option.unsandboxed )
      return true;

    var scripts = nb.find(".nb-cell.html script").length > 0;
    var queries = nb.find(".nb-cell.query").filter(function() {
      return $(this).data('run') == "onload";
    }).length > 0;
    var what;

    if ( scripts && queries )
      what = "JavaScript and queries that run when it is opened";
    else if ( scripts )
      what = "JavaScript";
    else if ( queries )
      what = "queries that run when it is opened";
    else
      return true;

    return window.confirm(
      "You are logged in with unrestricted (non-sandboxed) access.\n\n" +
      "This notebook contains " + what + ".  These run with your " +
      "permissions.  Only run them if you trust the author of this " +
      "notebook.\n\n" +
      "Run them?");
  }
}(jQuery));

		 /*******************************
		 *	    PLUGIN nbCell	*
		 *******************************/

(function($) {
  var pluginName = 'nbCell';
  var id = 0;				/* generate unique cell ids */

  /** @lends $.fn.nbCell */
  var methods = {
    /**
     * Create a new notebook cell
     * @param {options} [jQuery|Object] initialise the new cell from the saved
     * DOM or Object.
     */
    _init: function(options) {
      return this.each(function() {
	var elem = $(this);
	var data = {};			/* private data */
	var g;

	elem.data(pluginName, data);	/* store with element */
	elem.attr("tabIndex", -1);
	elem.attr("id", "nbc"+id++);

	if ( options instanceof jQuery ) {
	  elem.nbCell('restoreDOM', options);
	} else if ( options && options.type ) {
	  elem.nbCell('type', options.type);
	} else {
	  var close = glyphButton("remove-circle", "close", "Close",
				  "default", "xs");
	  elem.append(close);
	  $(close).addClass("close-select");
	  $(close).on("click", function() {
	    elem.nbCell('close');
	  });

	  var select = cell_type_select_div();
	  elem.append(select);

	  select.find(".btn-group").on("click", ".btn", function(ev) {
	    elem.nbCell('type', $(ev.target).data('type'));
	  });

	  elem.append($.el.div({class:"nb-type-more"},
			       typeMore(),
			       typeLess($.el.label("Insert notebook from " +
						   "local file "),
					fileInsertInput()[0])));
	}
      });
    },

    /**
     * (de)activate the current cell.
     */
    active: function(val) {
      return this.each(function() {
	var elem = $(this);
	var data = elem.data(pluginName);

	if ( val ) {
	  elem.addClass("active");
	  switch( data.type ) {
	    case "program":
	    { elem.find(".editor").prologEditor('makeCurrent');
	      break;
	    }
	    case "query":
	    { const used = elem.nbCell("program_cells");
	      const programs = elem.closest(".notebook")
				   .find(".nb-cell.program");
	      var prevprog = elem.nbCell('prev', ".program");
	      if ( prevprog )
		prevprog.find(".editor").prologEditor('makeCurrent');
	      programs.not(used).addClass("not-for-query");
	      used.addClass("for-query");
	      break;
	    }
	  }
	} else if ( elem.length > 0 ) {
	  elem.removeClass("active");
	  switch( data.type ) {
	    case "markdown":
	    case "html":
	      if ( elem.hasClass("runnable") ) {
		elem.nbCell('run');
	      }
	      break;
	  }
	}
      });
    },

    /**
     * Get the next/previous program cell.  Will eventually walk the
     * hierarchy if we add sections to the notebook.
     * @param String [selector] Add additional selection
     */

    next: function(sel) {
      var next = this.nextAll(".nb-cell"+(sel||"")).first();
      return next.length ? next : null;
    },

    prev: function(sel) {
      var prev = this.prevAll(".nb-cell"+(sel||"")).first();
      return prev.length ? prev : null;
    },

    ensure_in_view: function(where) {
      var top  = this.position().top;
      var view = this.closest(".nb-view");
      var stop = view.scrollTop();
      var vh   = view.height();

      if ( top > stop &&
	   top + this.height() < stop + vh )
	return;

      if ( where != 'top' ) {
	top = top + this.height() - vh + 40;
      }

      this.nbCell('active', true);
      view.scrollTop(top);
    },

    type: function(type) {
      var data = this.data(pluginName);
      if ( data.type != type ) {
	methods.type[type].apply(this);
	data.type = type;
	this.addClass(type);
	this.removeAttr("name");
	this.nbCell('assignName');
      }
      return this;
    },

    /**
     * Give the cells in a jQuery set a unique name inside their
     * notebook.
     */
    assignName: function() {
      return this.each(function() {
	var cell = $(this);

	if ( !cell.attr("name") ) {
	  var data   = cell.data(pluginName);
	  if ( data.type ) {
	    var prefix = cellTypes[data.type].prefix;
	    var nb     = cell.closest(".notebook");

	    for(i=1; ; i++) {
	      var name = prefix+i;
	      if ( nb.find("*[name="+name+"]").length == 0 ) {
		cell.attr("name", name);
		break;
	      }
	    }
	  }
	}
      });
    },

    /**
     * Run the current cell
     */
    run: function() {
      var args = arguments;

      return this.each(function() {
	var cell = $(this);
	if ( cell.hasClass("runnable") ) {
	  var data = cell.data(pluginName);

	  return methods.run[data.type].apply(cell, args);
	} else {
	  console.log("Cell is not runnable: ", cell);
	}
      });
    },

    runTabled: function() {
      return this.nbCell('run', {tabled:true});
    },

    onload: function() {
      var args = arguments;

      this.each(function() {
	var cell = $(this);
	var data = cell.data(pluginName);

	if ( methods.onload[data.type] )
	  methods.onload[data.type].apply(cell, args);
      });

      return this.nbCell('refresh');
    },

    close: function() {
      this.find(".prolog-runner").prologRunner('close');
      return this.remove();
    },

    refresh: function() {
      if ( this.hasClass("program") ) {
	const scope = this.nbCell('scope');
	let title;
	switch(scope)
	{ case 'local': title = "Used for first query below this cell"; break;
	  case 'below': title = "Used for all queries below this cell"; break;
	  case 'global': title = "Used for all queries in this notebook"; break;
	}
	this.find("a[data-action='background']")
            .attr('title', title);
      }
      return this;
    },

    getSettings: function() {
      return {
        tabled: this.data("tabled") == "true",
	run:    this.data("run")    == "onload",
	chunk:  parseInt(this.data("chunk")||"1"),
	name:   this.attr("name")
      };
    },

    /**
     * Present a modal that shows the current query properties and
     * allows for changing them.
     */
    settings: function() {
      var elem    = this;
      var current = this.nbCell('getSettings');

      function querySettingsBody() {
	this.append($.el.form(
          { class:"form-horizontal"
	  },
	  form.fields.checkboxes(
		[ { name: "tabled",
		    label: "table results",
		    value: current.tabled,
		    title: "Table results"
		  },
		  { name: "run",
		    label: "run on page load",
		    value: current.run,
		    title: "Run when document is loaded"
		  }
		], {col:3}),
	  form.fields.chunk(current.chunk),
	  form.fields.name(current.name||""),
	  form.fields.buttons(
	  { label: "Apply",
	    offset: 3,
	    action: function(ev, values) {
	      if ( values.tabled != current.tabled ) {
		if ( values.tabled )
		  elem.data("tabled", "true");
		else
		  elem.removeData("tabled");
	      }
	      if ( values.run != current.run ) {
		if ( values.run )
		  elem.data("run", "onload");
		else
		  elem.removeData("run");
	      }
	      if ( values.chunk != current.chunk ) {
		if ( values.chunk != 1 )
		  elem.data("chunk",  ""+values.chunk);
		else
		  elem.removeData("chunk");
	      }
	      var name = values.name ? values.name.trim() : "";
	      if (  name != current.name ) {
		if ( name )
		  elem.attr("name", name);
		else
		  elem.attr("name", null);
	      }
	      elem.closest(".notebook").notebook('checkModified');
	    }
	  })));
      }

      form.showDialog({ title: "Set options for query",
                        body: querySettingsBody
                      });
    },

    /**
     * Change the editor of a program cell to fixed (one line) height
     */
    singleline: function() {
      this.toggleClass("singleline");
      this.find(".editor").prologEditor('refresh');
      glyphButtonGlyph(this, "singleline",
		       this.hasClass("singleline")
				? "triangle-left"
				: "triangle-bottom");
      this.find("a[data-action=singleline]").blur();
      return this;
    },

    /**
     * Set/get the scope of the cell
     */
    scope: function(scope) {
      if ( scope )
      { if ( scope != this.nbCell('scope') )
	{ this.removeClass("background below");
	  switch(scope)
	  { case 'local': break;
	    case 'below': this.addClass("background below"); break;
	    case 'global': this.addClass("background"); break;
	  }
	}
      } else
      { if ( this.hasClass("background") )
	  return this.hasClass("below") ? 'below' : 'global';
	else
	  return 'local';
      }
    },

    next_scope: function(scope) {
      scope = scope||this.nbCell('scope');
      switch(scope)
      { case 'local': return 'below';
	case 'below': return 'global';
	case 'global': return 'local';
      }
    },

    /**
     * Toggle a program fragment to be background/non-background
     */
    background: function() {
      const next = this.nbCell('next_scope');
      this.nbCell('scope', next);
      this.find("a[data-action=background]").blur();
      this.closest(".notebook").notebook('checkModified');
      this.nbCell('refresh');
      return this;
    },

    /**
     * Returns all program cells in current notebook that are loaded
     * for executing the current cell. These are
     *
     *   - All global cells (.nbcell.background:not(.below))
     *   - All _below_ cells above current cell (.nbcell.background.below)
     *   - The last local cell above the current cell if there
     *     are no other program cells in between.
     *
     * The order of the set is defined by the order on the page.
     *
     * @return {jQuery} set of nbCell elements that form the
     * sources for the receiving query cell.
     */
    program_cells: function() {
      const programs = [];
      const elem = this;
      let before = true;
      let local;

      this.closest(".notebook").find(".nb-cell").each(function() {
	const c = $(this);
	if ( c.hasClass("program") )
	{ const scope = c.nbCell('scope');
	  if ( scope == 'local' )
	  { if ( before )
	      local = c;
	  } else
	  { local = 'undefined';

	    if ( scope == 'global' )
	      programs.push(c[0]);
	    else if ( scope == 'below' && before )
	      programs.push(c[0]);
	  }
	}
	if ( c.is(elem) )
	{ if ( local )
	  { programs.push(local[0]);
	    local = undefined;
	  }
	  before = false;
	}
      });

      const jprograms = $(programs);
      return jprograms;
    },

    programs: function() {
      var cells = this.nbCell('program_cells');
      return cells.find(".editor");
    },

    isEmpty: function() {
      return methods.isEmpty[this.data(pluginName).type].call(this);
    },

    saveDOM: function() {
      return methods.saveDOM[this.data(pluginName).type].call(this);
    },

    restoreDOM: function(dom) {
      var data = this.data(pluginName);

      function domCellType(dom) {
	for(var k in cellTypes) {
	  if ( cellTypes.hasOwnProperty(k) && dom.hasClass(k) )
	    return k;
	}
      }

      data.type = domCellType(dom);
      methods.restoreDOM[data.type].apply(this, arguments);
      this.addClass(data.type);
    },

    /**
     * Compute a state fingerprint for the current cell.
     */
    changeGen: function() {
      var type = this.data(pluginName).type;

      if ( type )
	return methods.changeGen[type].call(this);
      else
	return 0;
    },

    text: function() {
      return cellText(this);
    }
  }; // methods

		 /*******************************
		 *	     SET TYPE		*
		 *******************************/

  methods.type.markdown = function(options) {	/* markdown */
    var editor;
    var cell = this;

    options = options||{};
    options.mode = "markdown";
    options.fencedCodeBlockHighlighting = true;

    function setAttr(name) {
      if ( options[name] != undefined ) {
	cell.attr(name, ""+options[name]);
	delete options[name];
      }
    }
    setAttr("name");

    this.html("");
    this.append(editor=$.el.div({class:"editor"}));
    $(editor).prologEditor(options);
    this.addClass("runnable");
  }

  methods.type.html = function(options) {	/* HTML */
    var editor;
    var cell = this;

    options = options||{};
    options.mode = "htmlmixed";

    function setAttr(name) {
      if ( options[name] != undefined ) {
	cell.attr(name, ""+options[name]);
	delete options[name];
      }
    }
    setAttr("name");

    this.html("");
    this.append(editor=$.el.div({class:"editor"}));
    $(editor).prologEditor(options);
    this.addClass("runnable");
  }

  methods.type.program = function(options) {	/* program */
    var cell = this;
    var editor;

    options = options||{};
    options.autoCurrent = false;
    options.getSource = function() {
      var programs = cell.nbCell('programs');
      return programs.prologEditor('getSource', "source", true);
    };

    this.html("");

    var buttons = $.el.div(
      {class:"btn-group nb-cell-buttons", role:"group"},
      glyphButton("triangle-bottom", "singleline", "Show only first line",
		  "default", "xs"),
      imageButton("background", "Use as background program", "xs"));
    this.append(buttons,
		editor=$.el.div({class:"editor with-buttons"}));
    if ( options.background )
    { this.addClass("background");
    }
    if ( options.below )
    { this.addClass("below");
    }
    if ( options.singleline )
    { this.nbCell('singleline');
    }
    $(editor).prologEditor(options);
  }

  methods.type.query = function(options) {	/* query */
    var editor;
    var cell = this;

    this.html("");

    options = options||{};
    if ( options.tabled == undefined )
      options.tabled = preferences.getVal("tabled_results");

    function setData(name) {
      if ( options[name] != undefined ) {
	cell.data(name, ""+options[name]);
	delete options[name];
      }
    }
    function setAttr(name) {
      if ( options[name] != undefined ) {
	cell.attr(name, ""+options[name]);
	delete options[name];
      }
    }
    setData("tabled");
    setData("chunk");
    setData("run");
    setAttr("name");

    options = $.extend({}, options,
      { role: "query",
	sourceID: function() {
	  return cell.nbCell('programs').prologEditor('getSourceID');
	},
	prologQuery: function(q) {
	  cell.nbCell('run');
	}
      });

    var buttons = $.el.div(
      {class:"btn-group nb-cell-buttons", role:"group"},
      glyphButton("wrench", "settings", "Settings",
		  "default", "xs"),
      glyphButton("play", "run",       "Run query",
		  "primary", "xs"));

    function wrapSolution(a)
    { this.find(".editor.query").prologEditor('wrapSolution', $(a).text());
    }

    var menu = form.widgets.dropdownButton(
      $.el.span({class:"glyphicon glyphicon-menu-hamburger"}),
      { client: cell,
	divClass: "nb-query-menu",
        actions: {
	  "Aggregate (count all)": wrapSolution,
	  "--":			   null,
	  "Projection":		   wrapSolution,
	  "Order by":              wrapSolution,
	  "Distinct":              wrapSolution,
	  "Limit":		   wrapSolution
        }
      });

    this.append(buttons,
		$.el.div({class:"query with-buttons"},
			 menu,
			 $.el.span({class:"prolog-prompt"}, "?-"),
			 editor=$.el.div({class:"editor query"})));

    $(editor).prologEditor(options);
    this.addClass("runnable");
  }


		 /*******************************
		 *	    RUN BY TYPE		*
		 *******************************/

  methods.run.markdown = function(markdownText) {	/* markdown */
    var cell = this;

    markdownText = markdownText||cellText(this);

    function makeEditable(ev) {
      var cell = $(ev.target).closest(".nb-cell");
      var text = cell.data('markdownText');
      cell.removeData('markdownText');
      methods.type.markdown.call(cell, {value:text});
      cell.off("dblclick", makeEditable);
      cell.off("click", links.followLink);
    }


    function setHTML(data) {

      cell.html(data);
      cell.removeClass("runnable");
      cell.data('markdownText', markdownText);
      cell.on("dblclick", makeEditable);
      cell.on("click", "a", links.followLink);

      // call post rendering hooks
      var nbdata = cell.closest(".notebook").data('notebook');
      if ( nbdata && nbdata.markdown_post_renderer ) {
	for(var i=0; i<nbdata.markdown_post_renderer.length; i++) {
	  nbdata.markdown_post_renderer[i].call(cell);
	}
      }
    }

    if ( markdownText.trim() != "" )
    { backend.ajax(
      { type: "POST",
	url: config.http.locations.markdown,
	data: markdownText,
	contentType: "text/plain; charset=UTF-8",
	success: setHTML
      });
    } else
    { setHTML("<div class='nb-empty-markdown'>"+
	      "Empty markdown cell.  Double click to edit"+
	      "</div>");
    }
  };

  methods.run.html = function(htmlText, options) {
    var cell = this;

    options = options||{};
    if ( options.html == false )
    { runScripts();
      return;
    }

    htmlText = (htmlText||cellText(this)).trim();

    function makeEditable(ev) {
      if ( !( $(ev.target).is("input") || /* allow double click inside these */
	      $(ev.target).is("textarea")
	    ) ) {
	var cell = $(ev.target).closest(".nb-cell");
	var text = cell.data('htmlText');
	cell.removeData('htmlText');
	methods.type.html.call(cell, {value:text});
	cell.off("dblclick", makeEditable);
	cell.off("click", links.followLink);
      }
    }

    function runScripts() {
      if ( config.swish.notebook.eval_script == true &&
	   options.eval_script != false ) {
	var scripts = [];

	cell.find("script").each(function() {
	  var type = this.getAttribute('type')||"text/javascript";
	  if ( type == "text/javascript" )
	    scripts.push(this.textContent);
	});

	if ( scripts.length > 0 ) {
	  var script = "(function(notebook){" + scripts.join("\n") + "})";
	  var nb = new Notebook({
	    cell: cell[0]
	  });

	  try {
	    eval(script)(nb);
	  } catch(e) {
	    alert(e);
	  }
	}
      }
    }

    function runHTML(data) {
      cell[0].innerHTML = data;
      runScripts();
    }

    function setHTML(data) {
      runHTML(data);
      cell.removeClass("runnable");
      cell.data('htmlText', htmlText);
      cell.on("dblclick", makeEditable);
      cell.on("click", "a", links.followLink);
    }

    if ( htmlText != "" )
    { setHTML(htmlText);
    } else
    { setHTML("<div class='nb-placeholder'>"+
	      "Empty HTML cell.  Double click to edit"+
	      "</div>");
    }
  };

  methods.run.program = function() {		/* program */
    modal.alert("Please define a query to run this program");
  };

  /**
   * Run a query cell.
   * @param {Object} [options]
   * @param {Any}    [options.bindings] Initial bindings.  If this is a
   *		     string, it is simply prepended to the query.  If
   *		     it is an object, it is translated into a sequence
   *		     of Prolog unifications to bind the variables.
   * @param {Function} [options.success] Function run on success.  See
   *		     `prologRunner._init()`.
   * @param {Function} [options.complete] Function run on complete.  See
   *		     `prologRunner._init()`.
   */
  methods.run.query = function(options) {	/* query */
    var programs = this.nbCell('programs');
    var settings = this.nbCell('getSettings');
    var text     = cellText(this);

    options = options||{};
    if ( options.bindings ) {
      var pretext = "";
      if ( typeof(options.bindings) === 'string' ) {
	pretext = options.bindings;
      } else {
	for(var k in options.bindings) {
	  if ( options.bindings.hasOwnProperty(k) ) {
	    if ( pretext )
	      pretext += ", ";
	    pretext += k + " = " + Pengine.stringify(options.bindings[k]);
	  }
	}
      }
      if ( pretext )
	text = pretext + ", (" + prolog.trimFullStop(text) + ")";
    }
    var query = { source:       programs.prologEditor('getSource',
						      "source", true),
                  query:        text,
		  tabled:       settings.tabled||false,
		  chunk:        settings.chunk,
		  title:        false,
		  query_editor: this.find(".prolog-editor.query")
                };
    if ( programs[0]  )     query.editor   = programs[0];
    if ( options.success  ) query.success  = options.success;
    if ( options.complete ) query.complete = options.complete;

    var runner = $.el.div({class: "prolog-runner"});
    this.find(".prolog-runner").prologRunner('close');
    this.append(runner);
    $(runner).prologRunner(query);
  };

/* These methods are executed after all cells have been initialised */

  methods.onload.html = function() {
    return methods.run.html.call(this,
				 undefined,	/* text */
				 {html:false, eval_script:true});
  };


		 /*******************************
		 *	SAVE/RESTORE DOM	*
		 *******************************/

/* ---------------- saveDOM ---------------- */

  methods.saveDOM.markdown = function() {	/* markdown */
    var text = this.data('markdownText') || cellText(this);
    var dom  = $.el.div({class:"nb-cell markdown"}, text);

    function copyAttr(name) {
      var value;
      if ( (value=cell.attr(name)) && value ) {
	$(dom).attr(name, value);
      }
    }

    copyAttr("name");

    return dom;
  };

  methods.saveDOM.html = function() {		/* HTML */
    var text = this.data('htmlText') || cellText(this);
    var dom  = $.el.div({class:"nb-cell html"});

    // assume scripts are executed when put into the DOM
    $(dom).html(text);

    function copyAttr(name) {
      var value;
      if ( (value=cell.attr(name)) && value ) {
	$(dom).attr(name, value);
      }
    }
    copyAttr("name");

    return dom;
  };

  methods.saveDOM.program = function() {	/* program */
    var cell = this;
    var dom = $.el.div({class:"nb-cell program"}, cellText(this));

    function copyClassAttr(name) {
      if ( cell.hasClass(name) ) {
	$(dom).attr("data-"+name, true);
      }
    }
    function copyAttr(name) {
      var value;
      if ( (value=cell.attr(name)) && value ) {
	$(dom).attr(name, value);
      }
    }

    copyClassAttr("background");
    copyClassAttr("below");
    copyClassAttr("singleline");
    copyAttr("name");

    return dom;
  };

  methods.saveDOM.query = function() {		/* query */
    var cell = this;
    var dom  = $.el.div({class:"nb-cell query"}, cellText(this));

    function isDefault(name, value) {
      if ( name == 'tabled' && (!value || value == "false") ) return true;
      return false;
    }

    function copyData(name) {
      var value;
      if ( (value=cell.data(name)) && !isDefault(name,value) ) {
	$(dom).attr("data-"+name, value);
      }
    }
    function copyAttr(name) {
      var value;
      if ( (value=cell.attr(name)) && value ) {
	$(dom).attr(name, value);
      }
    }

    copyData("tabled");
    copyData("chunk");
    copyData("run");
    copyAttr("name");

    return dom;
  };

/* ---------------- restoreDOM ---------------- */

  methods.restoreDOM.markdown = function(dom) {	/* markdown */
    var cell = this;
    var text = dom.text().trim();

    cell.data('markdownText', text);

    function copyAttr(name) {
      var value;
      if ( (value=dom.attr(name)) && value ) {
	cell.attr(name, value);
      }
    }
    copyAttr("name");

    methods.run.markdown.call(this, text);
  };

  methods.restoreDOM.html = function(dom) {	/* HTML */
    var cell = this;

    function copyAttr(name) {
      var value;
      if ( (value=dom.attr(name)) && value ) {
	cell.attr(name, value);
      }
    }
    copyAttr("name");

    methods.run.html.call(this, dom.html(), {eval_script:false});
  };

  methods.restoreDOM.program = function(dom) {	/* program */
    var cell = this;
    var opts = { value:dom.text().trim() };

    function getAttr(name) {
      var value;
      if ( (value=dom.data(name)) ) {
	opts[name] = value;
      }
    }
    function copyAttr(name) {
      var value;
      if ( (value=dom.attr(name)) && value ) {
	cell.attr(name, value);
      }
    }

    getAttr("background");
    getAttr("below");
    getAttr("singleline");
    copyAttr("name");

    methods.type.program.call(this, opts);
  };

  methods.restoreDOM.query = function(dom) {	/* query */
    var opts = { value:dom.text().trim() };

    function getData(name) {
      var value;
      if ( (value=dom.data(name)) ) {
	if ( name == "chunk" )
	  opts.chunk = parseInt(value);
	else
	  opts[name] = value;
      }
    }
    function getAttr(name) {
      var value;
      if ( (value=dom.attr(name)) ) {
	opts[name] = value;
      }
    }

    getData("tabled");
    getData("chunk");
    getData("run");
    getAttr("name");
    if ( opts.tabled == undefined )
      opts.tabled = false;

    methods.type.query.call(this, opts);
  };

/* ---------------- changeGen ---------------- */

  methods.changeGen.markdown = function() {	/* markdown */
    var text = this.data('markdownText') || cellText(this);

    return sha1("M"+text.trim());
  };

  methods.changeGen.html = function() {	/* HTML */
    var text = this.data('htmlText') || cellText(this);

    return sha1("H"+text.trim());
  };

  methods.changeGen.program = function() {	/* program */
    var text = "P";
    var cell = this;

    function addClassAttr(name, key) {
      if ( cell.hasClass(name) )
	text += key;
    }

    addClassAttr("background", "B");
    addClassAttr("below", "D");
    addClassAttr("singleline", "S");

    text += "V"+cellText(this).trim();
    return sha1(text);
  };

  methods.changeGen.query = function() {	/* query */
    var text = "Q";
    var cell = this;

    function addData(name, key) {
      var value;

      if ( (value=cell.data(name)) )
	text += key+value;
    }
    function addAttr(name, key) {
      var value;

      if ( (value=cell.attr(name)) )
	text += key+value;
    }

    addData("tabled", "T");
    addData("chunk", "C");
    addData("run", "R");
    addAttr("name", "N");
    text += "V"+cellText(this).trim();

    return sha1(text);
  };

/* ---------------- isEmpty ---------------- */

  methods.isEmpty.markdown = function() {	/* markdown */
    var text = this.data('markdownText') || cellText(this);

    return text.trim() == "";
  };

  methods.isEmpty.html = function() {	/* HTML */
    var text = this.data('htmlText') || cellText(this);

    return text.trim() == "";
  };

  methods.isEmpty.program = function() {	/* program */
    return cellText(this).trim() == "";
  };

  methods.isEmpty.query = function() {		/* query */
    return cellText(this).trim() == "";
  };

		 /*******************************
		 *	     UTILITIES		*
		 *******************************/

  function cellText(cell) {
    return cell.find(".editor").prologEditor('getSource', undefined, true);
  }

  /**
   * Creates a file input that, after a file is selected, replaces
   * the cell with the content of the local file.
   */
  function fileInsertInput() {
    var form = $('<input type="file" name="file">');

    form.on("change", function(ev) {
      var reader = new FileReader();
      reader.onload = function(theFile) {
	var cell = $(ev.target).closest(".nb-cell");
	var nb   = cell.closest(".notebook");

	if ( nb.notebook('paste', reader.result) )
	  cell.remove();
      };
      reader.readAsText(ev.target.files[0]);

      ev.preventDefault();
      return false;
    });

    return form;
  }

  function typeMore() {
    var div = $('<div class="form-more">' +
		' <a href="#">more<a>' +
		'</div>');
    div.find("a").on("click", function(ev) {
      var more = $(ev.target).closest(".form-more");
      more.hide(400);
      more.next().show(400);
    });
    return div[0];
  }

  function typeLess() {
    var div = $('<div class="form-less" style="display:none">' +
		' <div><a href="#" class="less">less<a></div>' +
		'</div>');
    for(var i=0; i<arguments.length; i++) {
      div.append(arguments[i]);
    }
    div.find("a.less").on("click", function(ev) {
      var less = $(ev.target).closest(".form-less");
      less.hide(400);
      less.prev().show(400);
    });

    return div[0];
  }


  /**
   * <Class description>
   *
   * @class nbCell
   * @tutorial jquery-doc
   * @memberOf $.fn
   * @param {String|Object} [method] Either a method name or the jQuery
   * plugin initialization object.
   * @param [...] Zero or more arguments passed to the jQuery `method`
   */

  $.fn.nbCell = function(method) {
    if ( methods[method] ) {
      return methods[method]
	.apply(this, Array.prototype.slice.call(arguments, 1));
    } else if ( typeof method === 'object' || !method ) {
      return methods._init.apply(this, arguments);
    } else {
      $.error('Method ' + method + ' does not exist on jQuery.' + pluginName);
    }
  };
}(jQuery));

function glyphButton(glyph, action, title, style, size) {
  size = size||"sm";
  var btn = $.el.a({href:"#",
		    class:"btn btn-"+style+" btn-"+size+" action-"+action,
		    title:title, "data-action":action},
		   $.el.span({class:"glyphicon glyphicon-"+glyph}));

  return btn;
}

function imageButton(action, title, size) {
  size = size||"sm";
  var btn = $.el.a({href:"#",
		    class:"btn btn-default btn-image btn-"+size+" action-"+action,
		    title:title, "data-action":action},
		   $.el.span({class:"image-icon"}));

  return btn;
}

function glyphButtonGlyph(elem, action, glyph) {
  var span = elem.find("a[data-action="+action+"] > span.glyphicon");

  span.removeClass(function(i,s) {
    return s.match(/glyphicon-[-a-z]*/g).join(" ");
  }).addClass("glyphicon-"+glyph);
}

function sep() {
  return $.el.span({class:"menu-space"}, " ");
}

function notebook_menu() {
  return $.el.div({class:"nb-menu"},
		  $.el.div({class:"nb-menu-sense"},
			   $.el.div({class:"nb-menu-line"})));
}

function cell_type_select_div() {
  var g;
  var div = $.el.div({class:"nb-type-select"},
		     $.el.label("Create a "),
		     g=$.el.div({class:"btn-group",role:"group"}),
		     $.el.label("cell here"));

  for(var k in cellTypes) {
    if ( cellTypes.hasOwnProperty(k) )
      $(g).append($.el.button({ type:"button",
				class:"btn btn-default",
				"data-type":k
			      },
			      cellTypes[k].label));
  }

  return $(div);
}


		 /*******************************
		 *	 NOTEBOOK ClASS		*
		 *******************************/

function Notebook(options) {
  this.my_cell = options.cell;
}

/**
 * Create a Pengine from default arguments
 */
Notebook.prototype.swish = function(options) {
  var pcells = this.cell().nbCell("programs");
  var source = pcells.prologEditor('getSource', "source", true);

  if ( source )
    options.src = source;

  return $.swish(options);
}

/**
 * @param {String} [name] Return (query) cell with given name.  If
 * name is omitted, return the current cell.
 * @return {jQuery} Notebook cells
 */
Notebook.prototype.cell = function(name) {
  if ( name )
    return this.notebook().find('.nb-cell[name="'+name+'"]');
  else
    return $(this.my_cell);
};

/**
 * @returns {jQuery} the notebook as a whole.
 */
Notebook.prototype.notebook = function() {
  return $(this.my_cell).closest(".notebook");
};

/**
 * Run named query cell with bindings
 * @param {String} cell Name of the cell to run
 * @param {Object|String} [bindings] Bindings to pass to the query.
 */
Notebook.prototype.run = function(cell, bindings) {
  var options = {};
  if ( bindings )
    options.bindings = bindings;

  this.cell(cell).nbCell('run', options);
};

/**
 * Submit a form, calling a predicate
 * @param {String} formsel is the selector to find the form in the
 * notebook cell.
 * @param {Object} options
 * @param {String} options.predicate predicate to call.  The predicate
 * receives one argument, containing the form data as a dict.
 * @param {Function} options.onsuccess is the function run on successful
 * completion
 */
Notebook.prototype.submit = function(formsel, options) {
  var formel = this.$(formsel);
  var data   = form.serializeAsObject(formel);

  form.formError(formel, null);
  this.swish({
    ask: options.predicate+"(("+Pengine.stringify(data)+"))",
    onerror: function(data) { form.formError(formel, data); },
    onsuccess: options.onsuccess
  });
};

/**
  * Bind the query default button to this HTML cell.  The callback
  * function is passed an object with a method `run(bindings)`, where
  * `bindings` is an object holding `VarName: Value` keys.
  */
Notebook.prototype.bindQuery = function(a1, a2) {
  var that = this;
  var q;
  var func;

  if ( typeof(a1) == "function" && a2 == undefined ) {
    q = this.cell().nbCell('next', ".query");
    func = a1;
  } else {
    q = this.cell(a1);
    func = a2;
  }

  if ( q.length > 0 ) {
    q.find(".action-run").off("click").on("click", function(ev) {
      var query = {
        run: function(bindings) {
	  q.nbCell('run', {bindings:bindings});
	}
      };

      func.call(that, query);
      ev.preventDefault();
      return false;
    });
  } else {
    alert("No query named '"+cell+"'");
  }
};

/**
 * Hide the query and buttons of a named query cell
 * @param {String} cell is the name of the query cell to hide
 * @param {Boolean} [on] If `true` (default), hide the cell.
 */
Notebook.prototype.hideQuery = function(cell, on) {
  var q = this.cell(cell);
  if ( on == undefined )
    on = true;

  if ( q.length > 0 ) {
    if ( on == true ) {
      q.find(".nb-cell-buttons").hide();
      q.find(".query").hide();
    } else {
      q.find(".nb-cell-buttons").show();
      q.find(".query").show();
    }
  } else {
    alert("No query named '"+cell+"'");
  }
}

Notebook.prototype.$ = function(selector) {
  return this.cell().find(selector);
}

Notebook.prototype.loadCSS = function(url) {
  return utils.loadCSS(url);
}

/**
 * Add a hook that is called after a markdown cell is filled with
 * rendered HTML
 */

Notebook.prototype.markdown_post_renderer = function(f) {
  var data = this.notebook().data('notebook');

  if ( data ) {
    if ( data.markdown_post_renderer != undefined )
      data.markdown_post_renderer.push(f);
    else
      data.markdown_post_renderer = [f];
  }
}

});
