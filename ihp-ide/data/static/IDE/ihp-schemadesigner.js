
function initSchemaDesigner() {
    $('#nameInput, #colName').on('input', function() {
        var reservedKeywords = [ "_", "as", "case", "class", "data", "default", "deriving", "do", "else", "hiding", "if"
        , "import", "in", "infix", "infixl", "infixr", "instance", "let", "module", "newtype", "of", "qualified", "then"
        , "type", "where", "forall", "mdo", "family", "role", "pattern", "static", "group", "by", "using", "foreign", "export"
        , "label", "dynamic", "safe", "interruptible", "unsafe", "stdcall", "ccall", "capi", "prim", "javascript", "rec", "proc" ];
        if (reservedKeywords.includes(this.value)) {
            this.classList = "form-control is-invalid"
            var warning = document.createElement("div");
            warning.innerHTML =
		"'" + this.value + "' is a reserved keyword in Haskell. "
		+ "Consider renaming it to '"
		+ (this.dataset.tableNameSingular || 'something') + "_" + this.value
		+ "'.";
            warning.classList = "invalid-feedback";
            warning.setAttribute("id", "warningText");
            this.parentNode.insertBefore(warning, this.nextSibling);
        } else {
            $('#warningText').remove();
            this.classList = "form-control"
        }
    });
    const $newColumn = $('#new-column');
    const $typeSelector = $('#typeSelector');
    const $defaultSelector = $('#defaultSelector');
    let typeWasEdited = false;
    let manualDefaultValue;

    // Select2 emits a synthetic change before reporting the user's selection.
    $newColumn.find('#typeSelector, #defaultSelector')
        .off('.columnAutofill')
        .on('change.columnAutofill select2:select.columnAutofill', function (event) {
            if (event.originalEvent || event.type === 'select2:select') {
                if (this.id === 'typeSelector') {
                    typeWasEdited = true;
                } else {
                    manualDefaultValue = this.value;
                }
            }
        });

    $newColumn.find('input[name="name"]').off('input.columnAutofill').on('input.columnAutofill', function () {
        const name = this.value;
        let suggestedType;

        // user_id => UUID
        if (name.indexOf('_id') !== -1) {
            suggestedType = 'UUID';
        }

        // projects_count => INT
        if (name.indexOf('_count') !== -1) {
            suggestedType = 'INT';
        }

        // created_at => TIMESTAMP WITH TIMEZONE
        if (name.indexOf('_at') !== -1) {
            suggestedType = 'TIMESTAMP WITH TIME ZONE';
        }

        // is_ => BOOLEAN
        if (name.indexOf('is_') === 0) {
            suggestedType = 'BOOLEAN';
        }

        // date_ => DATE
        if (name.indexOf('date_') === 0) {
            suggestedType = 'DATE';
        }

        if (suggestedType && (!typeWasEdited || suggestedType === $typeSelector.val())) {
            $typeSelector.val(suggestedType).trigger('change', [true]);
        }
    });
    var $modal = $('.modal');
    var select2Options = $modal.length ? { tags: true, dropdownParent: $modal } : { tags: true };
    var select2SimpleOptions = $modal.length ? { dropdownParent: $modal } : {};
    $('.select2').select2(select2Options);
    $('.select2-simple').select2(select2SimpleOptions);
    $typeSelector.off('change.columnDefaults').on('change.columnDefaults', function (event, fromAutofill) {
        const previousDefault = manualDefaultValue === $defaultSelector.val()
            ? $defaultSelector.find(':selected')[0]
            : null;
        $defaultSelector.empty();

        switch (this.value) {
            case "UUID":
                if ($('div[data-attribute="' + $("#colName").val() +'"]').length == 0) {
                    var defaultUuidFn = document.body.getAttribute('data-default-uuid-function') || 'uuid_generate_v4()';
                    $defaultSelector
                        .append(new Option(defaultUuidFn, defaultUuidFn, true, true))
                        .append(new Option("no default", "", false, false));
                } else {
                    $defaultSelector.append(new Option("no default", "", true, true));
                }
                break;
            case "TIMESTAMP WITH TIME ZONE":
            case "TIMESTAMP WITHOUT TIME ZONE":
                $defaultSelector
                    .append(new Option("NOW()", 'NOW()', true, true))
                    .append(new Option("no default", "", false, false));
                break;
            case "TEXT":
                $defaultSelector
                    .append(new Option("no default", "", true, true))
                    .append(new Option("\"\"", "''", false, false));
                break;
            case "INT":
                $defaultSelector
                    .append(new Option("no default", "", true, true))
                    .append(new Option("0", "0", false, false));
                break;
            case "BOOLEAN":
                $defaultSelector
                    .append(new Option("false", "false", true, true))
                    .append(new Option("true", "true", false, false))
                    .append(new Option("no default", "", false, false));
                break;
            default:
                $defaultSelector.append(new Option("no default", "", true, true));
                break;
        }

        if (previousDefault && fromAutofill) {
            $defaultSelector.val(previousDefault.value);
            if ($defaultSelector.val() === null) {
                $defaultSelector.append(new Option(previousDefault.text, previousDefault.value, false, true));
            }
        } else if (!previousDefault || previousDefault.value !== $defaultSelector.val()) {
            manualDefaultValue = undefined;
        }

        $defaultSelector.trigger('change');
    });
    $('#allowNull').change(function() {
        if ($('#allowNull').is(":checked")) {
            if(0 == $("#defaultSelector option:contains('NULL')").length)
                $('#defaultSelector').append(new Option("NULL", "NULL", true, true));
        } else {
            $("#defaultSelector option[value='NULL']").remove();
        }
    });
    $('#isArray').change(function() {
        if ($('#isArray').is(":checked")) {
            if(0 == $("#defaultSelector option:contains(\"'{}'\")").length)
                $('#defaultSelector').append(new Option("'{}'", "'{}'", true, true));
        } else {
            $("#defaultSelector option[value=\"'{}'\"]").remove();
        }
    });
    $("#colName").on('input', function () {
        $('.ref').hide();
        $('.ref > input').prop('checked', false);
        $('div[data-attribute="' + $("#colName").val() +'"]').show();
        $('div[data-attribute="' + $("#colName").val() +'"] > input').prop('checked', true);
        $('input[name="referenceTable"]').val($('div[data-attribute="' + $("#colName").val() +'"]').data("table"));
    });

    initEnumValueNameSnakeCaseCheck();
    closeModalOnEscape();
}

function initCodeEditor() {
    var editorEl = document.getElementById('editor');
    if (!editorEl) return;

    var editor;
    function initAce() {
        ace.require("ace/ext/language_tools");
        editor = ace.edit(editorEl);
        editor.setTheme("ace/theme/solarized_dark");
        editor.session.setMode("ace/mode/sql");
        editor.setShowPrintMargin(false);
        editor.setOptions({
            enableBasicAutocompletion: true,
            enableLiveAutocompletion: true
        });
        window.onbeforeunload = confirmExit;
        function confirmExit() {
            if (!editor.session.getUndoManager().isClean()) {
                return "You have unsaved changes. Do you want to leave the Editor?";
            }
        }
    }

    function initSaveButton() {
        var saveButton = document.getElementById("save-button");
        saveButton.disabled = true;
        saveButton.addEventListener("click", function saveSchema() {
            editor.session.getUndoManager().markClean()
            saveButton.disabled = editor.session.getUndoManager().isClean()
            var form = document.createElement('form');
            form.action = document.location.origin + "/SaveCode";
            form.method = 'POST';

            var methodInput = document.createElement('input');
            console.log(form.action);
            methodInput.type = 'hidden';
            methodInput.name = 'schemaSql';
            methodInput.value = editor.getValue();

            form.appendChild(methodInput);

            document.body.appendChild(form);
            form.submit();
        });

        editor.on("input", function() {
            saveButton.disabled = editor.session.getUndoManager().isClean()
        });
    }

    initAce();
    initSaveButton();
}

function initTooltip() {
    // Remove any orphaned tooltip elements left over from Turbolinks/morphdom transitions
    document.querySelectorAll('body > .tooltip').forEach(function (el) { el.remove(); });

    document.querySelectorAll('[data-bs-toggle="tooltip"]').forEach(function (el) {
        var existing = bootstrap.Tooltip.getInstance(el);
        if (existing) existing.dispose();
        new bootstrap.Tooltip(el, { container: 'body', popperConfig: { strategy: 'fixed' } });
    });
}

document.addEventListener('turbolinks:load', initSchemaDesigner);
document.addEventListener('turbolinks:load', initCodeEditor);
document.addEventListener('turbolinks:load', initQueryAce);
document.addEventListener('turbolinks:load', initTooltip);
document.addEventListener('turbolinks:load', initDataEditorForeignKeyAutocomplete);

// Dispose all tooltips before Turbolinks replaces the page to prevent orphaned tooltip elements
document.addEventListener('turbolinks:before-render', function () {
    document.querySelectorAll('[data-bs-toggle="tooltip"]').forEach(function (el) {
        var existing = bootstrap.Tooltip.getInstance(el);
        if (existing) existing.dispose();
    });
});

function initQueryAce() {
    var editorEl = document.getElementById('queryInput');
    if (!editorEl) return;
    var editor = ace.edit(editorEl);
    var existingValue = editor.getValue();
    editor.destroy();
    function initAce() {
        ace.require("ace/ext/language_tools");
        editor = ace.edit(editorEl);
        editor.setValue(existingValue, 1);
        editor.setTheme("ace/theme/solarized_dark");
        editor.session.setMode("ace/mode/sql");
        editor.setShowPrintMargin(false);
        editor.setOptions({
            enableBasicAutocompletion: true,
            enableLiveAutocompletion: true,
            showGutter: false,
            maxLines: 1
        });
        editor.commands.bindKey("Enter|Shift-Enter", function() {
            window.location = "/ShowQuery?query=" + editor.getValue();
        });
    }
    initAce();
    editor.focus();
    editor.navigateFileEnd();
}


function fillField(id, value, isBoolean) {
    if (isBoolean) {
        setCheckboxSqlMode(id, true)
        var inputField = document.getElementById(id + "-alt");
    } else {
        setSqlMode(id, true);
        var inputField = document.getElementById(id + "-input");
    }
    var sqlModeBox = document.getElementById(id + "-sqlbox");
    inputField.value = value;
    sqlModeBox.checked = true;
}

function sqlModeCheckbox(id, checkbox, isBoolean) {
    if (isBoolean) {
        setCheckboxSqlMode(id, checkbox.checked)
    } else {
        setSqlMode(id, checkbox.checked);
    }
}

function setSqlMode(id, sqlMode) {
    var inputField = document.getElementById(id + "-input");
    if (sqlMode) {
        inputField.className = "form-control font-monospace text-secondary bg-light"
    } else {
        inputField.className = "form-control";
    }
}

function stopSqlModeOnInput(id) {
    var sqlModeBox = document.getElementById(id + "-sqlbox");
    sqlModeBox.checked = false;
    setSqlMode(id, false);
}

function setCheckboxSqlMode(id, sqlMode) {
    var inputField = document.getElementById(id + "-input");
    var hiddenField = document.getElementById(id + "-hidden");
    var checkBoxContainer = document.getElementById(id + "-boxcontainer");
    var altField = document.getElementById(id + "-alt");
    if (sqlMode) {
        inputField.className = "d-none";
        inputField.name = id + "-inactive";
        hiddenField.name = id + "-inactive";
        altField.className = "form-control font-monospace text-secondary bg-light";
        altField.name = id;
        checkBoxContainer.className = "d-none";
        
    } else {
        inputField.className = "";
        inputField.name = id;
        hiddenField.name = id;
        altField.className = "d-none";
        altField.name = id + "-inactive";
        checkBoxContainer.className = "form-control";
    }
}

/** Shows a warning if a new enum value is going to be added that is not in snake case */
function initEnumValueNameSnakeCaseCheck() {
    const input = document.querySelector('input[name="enumValueName"]');
    if (!input) {
        return;
    }

    input.onkeyup = event => {
        const enumValueName = event.target.value;
        const isCamelCase = /[A-Z]/.test(enumValueName)

        if (isCamelCase) {
            input.classList.add('is-invalid');
        } else {
            input.classList.remove('is-invalid');
        }
    }
}

function closeModalOnEscape() {
    document.addEventListener('keydown', event => {
        const escKey = 27;
        if (event.keyCode != escKey) {
            return;
        }

        const modalBackdrop = document.getElementById('modal-backdrop');
        modalBackdrop?.click();
    })
}

// Triggers a call to window.onbeforeunload if needed
// https://github.com/digitallyinduced/ihp/issues/954
function checkBeforeUnload() {
    if (window.onbeforeunload) {
        var r = window.onbeforeunload();
        if (!r) {
            return;
        }

        if (confirm(r)) {
            event.preventDefault();
            event.stopPropagation();
        } else {
            window.onbeforeunload = null;
        }
    }
}


function initDataEditorForeignKeyAutocomplete() {
    const elements = document.querySelectorAll('.form-control.is-foreign-key-column');

    var $modal = $('.modal');
    for (const element of elements) {
        var options = {
            ajax: {
                url: element.dataset.selectUrl,
                processResults: data => ({
                    results: data.map(row => {
                        row._originalKeys = Object.keys(row);
                        return row;
                    })
                }),
                cache: true
            },
            templateResult: row => {
                const result = document.createElement('div');
                result.classList.add('record');

                const keys = row._originalKeys || Object.keys(row);
                for (const key of keys) {
                    const keyValueContainer = document.createElement('span');
                    keyValueContainer.classList.add('key-value-container');

                    const keyNode = document.createElement('span');
                    keyNode.classList.add('key');
                    keyNode.appendChild(document.createTextNode(key));

                    const valueNode = document.createElement('span');
                    valueNode.classList.add('value');
                    valueNode.appendChild(document.createTextNode(row[key]));


                    keyValueContainer.appendChild(keyNode);
                    keyValueContainer.appendChild(valueNode);

                    result.appendChild(keyValueContainer);
                }
                return result;
            },
            templateSelection: row => {
                if ('name' in row) {
                    return row.name;
                }
                if ('email' in row) {
                    return row.email;
                }

                return row.id;
            },
            placeholder:' Search ...'
        };
        if ($modal.length) options.dropdownParent = $modal;
        $(element).select2(options);
    }
}