module.exports = {

    // =========================================================================
    // 1. INPUT MODE TOGGLE (Variables vs. Matrix Table)
    // =========================================================================
    input_mode_changed: function(ui, event) {
        module.exports.updateInputModeVisibility(ui);
    },

    updateInputModeVisibility: function(ui) {
        if (!ui.input_mode || !ui.variables_panel) return;

        const mode = ui.input_mode.value();
        const isMatrix = (mode === 'use_matrix');

        // Toggle Variables Panel
        if (isMatrix) {
            ui.variables_panel.$el.hide();
        } else {
            ui.variables_panel.$el.show();
        }

        // Toggle Table/Matrix input container (if present in current view)
        if (ui.table_input_container && ui.table_input_container.$el) {
            if (isMatrix) {
                ui.table_input_container.$el.show();
            } else {
                ui.table_input_container.$el.hide();
            }
        }

        // Toggle Summary input container (if present in current view)
        if (ui.summary_input_container && ui.summary_input_container.$el) {
            if (isMatrix) {
                ui.summary_input_container.$el.show();
            } else {
                ui.summary_input_container.$el.hide();
            }
        }
        
        // Toggle Summary input container (two groups)
        if (ui.summary_2g_input_container && ui.summary_2g_input_container.$el) {
            if (isMatrix) {
                ui.summary_2g_input_container.$el.show();
            } else {
                ui.summary_2g_input_container.$el.hide();
            }
        }
        
        // Toggle Summary Proportion input container (Categorical)
        if (ui.summary_p_input_container && ui.summary_p_input_container.$el) {
            if (isMatrix) {
                ui.summary_p_input_container.$el.show();
            } else {
                ui.summary_p_input_container.$el.hide();
            }
        }
        
        // Toggle Summary Proportion input container (Two groups)
        if (ui.summary_p_2g_input_container && ui.summary_p_2g_input_container.$el) {
            if (isMatrix) {
                ui.summary_p_2g_input_container.$el.show();
            } else {
                ui.summary_p_2g_input_container.$el.hide();
            }
        }
    },

    // =========================================================================
    // SHARED STYLES (Used by Size Sliders and Smooth Span)
    // =========================================================================
    getSharedSliderStyles: function() {
        return `
            <style>
                .slick-slider {
                    -webkit-appearance: none; appearance: none; flex-grow: 1; height: 6px;
                    background: #e2e8f0; border-radius: 9999px; outline: none; margin: 0; transition: background 0.2s ease;
                }
                .slick-slider:hover { background: #cbd5e1; }
                .slick-slider::-webkit-slider-thumb {
                    -webkit-appearance: none; appearance: none; width: 14px; height: 14px;
                    border-radius: 50%; background: #185adb; cursor: pointer;
                    box-shadow: 0 2px 5px rgba(24, 90, 219, 0.25); transition: transform 0.1s ease, background-color 0.1s ease;
                }
                .slick-slider::-webkit-slider-thumb:hover {
                    background: #0f44ab; transform: scale(1.2); box-shadow: 0 2px 7px rgba(24, 90, 219, 0.4);
                }
                .univ-panel { padding: 12px; border: 1px solid #dcdcdc; background-color: #f9f9f9; border-radius: 6px; font-family: sans-serif; margin-bottom: 10px; margin-top: 5px; width: 100%; box-sizing: border-box; }
                .univ-row { display: flex; align-items: center; background: white; padding: 6px 12px; border: 1px solid #ddd; border-radius: 4px; gap: 12px; box-sizing: border-box; margin-bottom: 6px; }
                .univ-row:last-child { margin-bottom: 0; }
                .univ-label { font-size: 12px; font-weight: bold; color: #444; width: 95px; flex-shrink: 0; }
                .univ-val { font-size: 12px; font-weight: bold; width: 35px; text-align: right; color: #333; }
            </style>
        `;
    },

    // =========================================================================
    // 2a. DYNAMIC SLIDERS (Sizes)
    // =========================================================================
    size_inputs_creating: function(ui, event) {
        if (!ui.size_inputs) return;
        let $element = ui.size_inputs.$el;

        let htmlContent = module.exports.getSharedSliderStyles() + `
            <div class="univ-panel">
                <div style="display: flex; flex-direction: column;">
        `;

        const sliders = [
            { name: 'font_size', id: 'font', label: 'Font Size', min: 8, max: 30, step: 1, def: 12, fix: 0 },
            { name: 'point_size', id: 'point', label: 'Point Size', min: 1, max: 15, step: 1, def: 2, fix: 1 },
            { name: 'fontlabel_size', id: 'fontlabel', label: 'Font Label Size', min: 1, max: 15, step: 1, def: 2, fix: 1 },
            { name: 'line_size', id: 'line', label: 'Line Size', min: 0.2, max: 3.0, step: 0.1, def: 1.0, fix: 1 }
        ];

        sliders.forEach(s => {
            if (ui[s.name]) {
                let initVal = (ui[s.name].value() !== null) ? ui[s.name].value() : s.def;
                htmlContent += `
                    <div class="univ-row">
                        <span class="univ-label">${s.label}</span>
                        <input type="range" id="${s.id}-slider" name="${s.name}" class="slick-slider" min="${s.min}" max="${s.max}" step="${s.step}" value="${initVal}">
                        <span id="${s.id}-display" class="univ-val">${parseFloat(initVal).toFixed(s.fix)}</span>
                    </div>`;
            }
        });

        htmlContent += `</div></div>`;
        $element.html(htmlContent);

        // Bind events
        sliders.forEach(s => {
            if (ui[s.name]) {
                $element.find(`#${s.id}-slider`).on('input', function() {
                    const parsedVal = parseFloat(this.value);
                    $element.find(`#${s.id}-display`).text(parsedVal.toFixed(s.fix));
                    ui[s.name].setValue(parsedVal);
                });
            }
        });
    },

    // =========================================================================
    // 2b. DYNAMIC STEPPERS (Decimals) - Single Line Layout
    // =========================================================================
    decimal_inputs_creating: function(ui, event) {
        if (!ui.decimal_inputs) return;
        let $element = ui.decimal_inputs.$el;

        // Flexbox styles to put the title and steppers on one horizontal line
        let htmlContent = `
            <style>
                .dec-panel { 
                    display: flex; align-items: center; flex-wrap: wrap; gap: 8px 10px;
                    padding: 4px 0; font-family: inherit; width: 100%; 
                    box-sizing: border-box; margin-bottom: 10px; 
                }
                .dec-main-label {
                    font-size: 12px; font-weight: 600; color: #333; flex-shrink: 0; margin-left: 0;
                }
                .dec-row { 
                    display: flex; align-items: center; gap: 5px;
                }
                .dec-label { 
                    font-size: 12px; font-weight: normal; color: #333; flex-shrink: 0; 
                }
                
                /* Stepper container & buttons */
                .dec-stepper {
                    display: inline-flex; align-items: center;
                    border: 1px solid #cbd5e1; border-radius: 4px;
                    overflow: hidden; background: #fff;
                }
                .dec-btn {
                    background: #f8fafc; border: none; color: #334155;
                    font-size: 12px; font-weight: bold; width: 20px; height: 20px;
                    display: flex; align-items: center; justify-content: center;
                    cursor: pointer; padding: 0; line-height: 1;
                    user-select: none; transition: background-color 0.15s ease, color 0.15s ease;
                }
                .dec-btn:hover:not(:disabled) {
                    background: #185adb; color: #fff;
                }
                .dec-btn:active:not(:disabled) {
                    background: #0f44ab;
                }
                .dec-btn:disabled {
                    opacity: 0.4; cursor: not-allowed;
                }
                .dec-val { 
                    font-size: 11px; font-weight: bold; color: #333; 
                    width: 20px; text-align: center; flex-shrink: 0;
                    border-left: 1px solid #e2e8f0; border-right: 1px solid #e2e8f0;
                    line-height: 20px;
                }
            </style>
            <div class="dec-panel">
                <span class="dec-main-label">Decimals:</span>
        `;

        const controls = [
            { name: 'nd_num',      id: 'dec1', label: 'Numerical',   min: 0, max: 5, step: 1, def: 1, fix: 0 },
            { name: 'nd_cat',      id: 'dec2', label: 'Categorical', min: 0, max: 5, step: 1, def: 1, fix: 0 },
            { name: 'nd_betas',    id: 'dec3', label: 'β',       min: 0, max: 5, step: 1, def: 2, fix: 0 },
            { name: 'nd_expbetas', id: 'dec4', label: 'exp(β)', min: 0, max: 5, step: 1, def: 2, fix: 0 }
        ];

        controls.forEach(s => {
            if (ui[s.name]) {
                let initVal = (ui[s.name].value() !== null) ? parseFloat(ui[s.name].value()) : s.def;
                htmlContent += `
                    <div class="dec-row">
                        <span class="dec-label">${s.label}</span>
                        <div class="dec-stepper" id="${s.id}-control" data-name="${s.name}">
                            <button type="button" id="${s.id}-minus" class="dec-btn" ${initVal <= s.min ? 'disabled' : ''}>-</button>
                            <span id="${s.id}-display" class="dec-val">${initVal.toFixed(s.fix)}</span>
                            <button type="button" id="${s.id}-plus" class="dec-btn" ${initVal >= s.max ? 'disabled' : ''}>+</button>
                        </div>
                    </div>`;
            }
        });

        htmlContent += `</div>`;
        $element.html(htmlContent);

        // Bind events
        controls.forEach(s => {
            if (ui[s.name]) {
                const updateValue = (delta) => {
                    let currentVal = (ui[s.name].value() !== null) ? parseFloat(ui[s.name].value()) : s.def;
                    let newVal = Math.min(s.max, Math.max(s.min, currentVal + delta));
                    
                    $element.find(`#${s.id}-display`).text(newVal.toFixed(s.fix));
                    $element.find(`#${s.id}-minus`).prop('disabled', newVal <= s.min);
                    $element.find(`#${s.id}-plus`).prop('disabled', newVal >= s.max);
                    
                    ui[s.name].setValue(newVal);
                };

                $element.find(`#${s.id}-minus`).on('click', function() {
                    updateValue(-s.step);
                });

                $element.find(`#${s.id}-plus`).on('click', function() {
                    updateValue(s.step);
                });
            }
        });
    },

    // =========================================================================
    // 2b_bis. DYNAMIC STEPPERS (Decimals) - Aligned Two-Row Grid Layout
    // =========================================================================
    decimal_inputs_creating: function(ui, event) {
        if (!ui.decimal_inputs) return;
        let $element = ui.decimal_inputs.$el;

        let htmlContent = `
            <style>
                .dec-panel { 
                    display: grid;
                    grid-template-columns: auto auto auto auto auto;
                    align-items: center;
                    justify-content: start;
                    gap: 6px 8px;
                    padding: 4px 0; font-family: inherit; width: 100%; 
                    box-sizing: border-box; margin-bottom: 10px; 
                }
                .dec-main-label {
                    font-size: 12px; font-weight: 600; color: #333; margin-right: 4px;
                }
                .dec-label { 
                    font-size: 12px; font-weight: normal; color: #333;
                    text-align: right;
                    justify-self: end;
                }
                .dec-col2-label {
                    margin-left: 10px;
                }
                
                /* Stepper container & buttons */
                .dec-stepper {
                    display: inline-flex; align-items: center;
                    border: 1px solid #cbd5e1; border-radius: 4px;
                    overflow: hidden; background: #fff;
                }
                .dec-btn {
                    background: #f8fafc; border: none; color: #334155;
                    font-size: 12px; font-weight: bold; width: 20px; height: 20px;
                    display: flex; align-items: center; justify-content: center;
                    cursor: pointer; padding: 0; line-height: 1;
                    user-select: none; transition: background-color 0.15s ease, color 0.15s ease;
                }
                .dec-btn:hover:not(:disabled) {
                    background: #185adb; color: #fff;
                }
                .dec-btn:active:not(:disabled) {
                    background: #0f44ab;
                }
                .dec-btn:disabled {
                    opacity: 0.4; cursor: not-allowed;
                }
                .dec-val { 
                    font-size: 11px; font-weight: bold; color: #333; 
                    width: 20px; text-align: center; flex-shrink: 0;
                    border-left: 1px solid #e2e8f0; border-right: 1px solid #e2e8f0;
                    line-height: 20px;
                }
            </style>
            <div class="dec-panel">
        `;

        const row1Controls = [
            { name: 'nd_num',      id: 'dec1', label: 'Numerical',   min: 0, max: 5, step: 1, def: 1, fix: 0 },
            { name: 'nd_cat',      id: 'dec2', label: 'Categorical', min: 0, max: 5, step: 1, def: 1, fix: 0 }
        ];

        const row2Controls = [
            { name: 'nd_betas',    id: 'dec3', label: 'β',           min: 0, max: 5, step: 1, def: 2, fix: 0 },
            { name: 'nd_expbetas', id: 'dec4', label: 'exp(β)',      min: 0, max: 5, step: 1, def: 2, fix: 0 }
        ];

        const renderCells = (s, isSecondCol) => {
            let initVal = (ui[s.name].value() !== null) ? parseFloat(ui[s.name].value()) : s.def;
            let extraClass = isSecondCol ? ' dec-col2-label' : '';
            return `
                <span class="dec-label${extraClass}">${s.label}</span>
                <div class="dec-stepper" id="${s.id}-control" data-name="${s.name}">
                    <button type="button" id="${s.id}-minus" class="dec-btn" ${initVal <= s.min ? 'disabled' : ''}>-</button>
                    <span id="${s.id}-display" class="dec-val">${initVal.toFixed(s.fix)}</span>
                    <button type="button" id="${s.id}-plus" class="dec-btn" ${initVal >= s.max ? 'disabled' : ''}>+</button>
                </div>`;
        };

        const activeRow1 = row1Controls.filter(s => ui[s.name]);
        const activeRow2 = row2Controls.filter(s => ui[s.name]);

        if (activeRow1.length > 0) {
            htmlContent += `<span class="dec-main-label">Decimals:</span>`;
            activeRow1.forEach((s, idx) => { htmlContent += renderCells(s, idx === 1); });
            if (activeRow1.length === 1) htmlContent += `<span></span><span></span>`;
        }

        if (activeRow2.length > 0) {
            htmlContent += (activeRow1.length > 0)
                ? `<span></span>`
                : `<span class="dec-main-label">Decimals:</span>`;
            activeRow2.forEach((s, idx) => { htmlContent += renderCells(s, idx === 1); });
            if (activeRow2.length === 1) htmlContent += `<span></span><span></span>`;
        }

        htmlContent += `</div>`;
        $element.html(htmlContent);

        // Bind events across all active controls
        [...activeRow1, ...activeRow2].forEach(s => {
            const updateValue = (delta) => {
                let currentVal = (ui[s.name].value() !== null) ? parseFloat(ui[s.name].value()) : s.def;
                let newVal = Math.min(s.max, Math.max(s.min, currentVal + delta));
                
                $element.find(`#${s.id}-display`).text(newVal.toFixed(s.fix));
                $element.find(`#${s.id}-minus`).prop('disabled', newVal <= s.min);
                $element.find(`#${s.id}-plus`).prop('disabled', newVal >= s.max);
                
                ui[s.name].setValue(newVal);
            };

            $element.find(`#${s.id}-minus`).on('click', function() {
                updateValue(-s.step);
            });

            $element.find(`#${s.id}-plus`).on('click', function() {
                updateValue(s.step);
            });
        });
    },
    
    
    
    // =========================================================================
    // 2b_ter. DYNAMIC STEPPER (Tolerance Level) - Single Line Layout
    // =========================================================================
    tol_inputs_creating: function(ui, event) {
        if (!ui.tol_inputs) return;
        let $element = ui.tol_inputs.$el;

        let htmlContent = `
            <style>
                .tol-panel { 
                    display: flex; align-items: center; gap: 10px;
                    padding: 4px 0; font-family: inherit; width: 100%; 
                    box-sizing: border-box; margin-bottom: 10px; 
                }
                .tol-main-label {
                    font-size: 12px; font-weight: 600; color: #333; flex-shrink: 0; margin-left: 0;
                }
                .tol-row { 
                    display: flex; align-items: center; gap: 6px;
                }
                
                /* Stepper container & buttons */
                .tol-stepper {
                    display: inline-flex; align-items: center;
                    border: 1px solid #cbd5e1; border-radius: 4px;
                    overflow: hidden; background: #fff;
                }
                .tol-btn {
                    background: #f8fafc; border: none; color: #334155;
                    font-size: 12px; font-weight: bold; width: 20px; height: 20px;
                    display: flex; align-items: center; justify-content: center;
                    cursor: pointer; padding: 0; line-height: 1;
                    user-select: none; transition: background-color 0.15s ease, color 0.15s ease;
                }
                .tol-btn:hover:not(:disabled) {
                    background: #185adb; color: #fff;
                }
                .tol-btn:active:not(:disabled) {
                    background: #0f44ab;
                }
                .tol-btn:disabled {
                    opacity: 0.4; cursor: not-allowed;
                }
                .tol-val { 
                    font-size: 11px; font-weight: bold; color: #333; 
                    width: 42px; text-align: center; flex-shrink: 0;
                    border-left: 1px solid #e2e8f0; border-right: 1px solid #e2e8f0;
                    line-height: 20px;
                }
            </style>
            <div class="tol-panel">
                <span class="tol-main-label">Proportion Covered (%):</span>
        `;

        const controls = [
            { name: 'tol_level', id: 'tol1', min: 9.5, max: 99.5, step: 0.5, def: 95, fix: 1 }
        ];

        controls.forEach(s => {
            if (ui[s.name]) {
                let initVal = (ui[s.name].value() !== null) ? parseFloat(ui[s.name].value()) : s.def;
                htmlContent += `
                    <div class="tol-row">
                        <div class="tol-stepper" id="${s.id}-control" data-name="${s.name}">
                            <button type="button" id="${s.id}-minus" class="tol-btn" ${initVal <= s.min ? 'disabled' : ''}>-</button>
                            <span id="${s.id}-display" class="tol-val">${initVal.toFixed(s.fix)}%</span>
                            <button type="button" id="${s.id}-plus" class="tol-btn" ${initVal >= s.max ? 'disabled' : ''}>+</button>
                        </div>
                    </div>`;
            }
        });

        htmlContent += `</div>`;
        $element.html(htmlContent);

        // Bind events
        controls.forEach(s => {
            if (ui[s.name]) {
                const updateValue = (delta) => {
                    let currentVal = (ui[s.name].value() !== null) ? parseFloat(ui[s.name].value()) : s.def;
                    let rawVal = Math.round((currentVal + delta) * 10) / 10;
                    let newVal = Math.min(s.max, Math.max(s.min, rawVal));
                    
                    $element.find(`#${s.id}-display`).text(`${newVal.toFixed(s.fix)}%`);
                    $element.find(`#${s.id}-minus`).prop('disabled', newVal <= s.min);
                    $element.find(`#${s.id}-plus`).prop('disabled', newVal >= s.max);
                    
                    ui[s.name].setValue(newVal);
                };

                $element.find(`#${s.id}-minus`).on('click', function() {
                    updateValue(-s.step);
                });

                $element.find(`#${s.id}-plus`).on('click', function() {
                    updateValue(s.step);
                });
            }
        });
    },
    
    // =========================================================================
    // 2b_quater. DYNAMIC STEPPER (Significance Level) - Single Line Layout
    // =========================================================================
    sig_inputs_creating: function(ui, event) {
        if (!ui.sig_inputs) return;
        let $element = ui.sig_inputs.$el;

        let htmlContent = `
            <style>
                .sig-panel { 
                    display: flex; align-items: center; gap: 10px;
                    padding: 4px 0; font-family: inherit; width: 100%; 
                    box-sizing: border-box; margin-bottom: 10px; 
                }
                .sig-main-label {
                    font-size: 12px; font-weight: 600; color: #333; flex-shrink: 0; margin-left: 0;
                }
                .sig-row { 
                    display: flex; align-items: center; gap: 6px;
                }
                
                /* Stepper container & buttons */
                .sig-stepper {
                    display: inline-flex; align-items: center;
                    border: 1px solid #cbd5e1; border-radius: 4px;
                    overflow: hidden; background: #fff;
                }
                .sig-btn {
                    background: #f8fafc; border: none; color: #334155;
                    font-size: 12px; font-weight: bold; width: 20px; height: 20px;
                    display: flex; align-items: center; justify-content: center;
                    cursor: pointer; padding: 0; line-height: 1;
                    user-select: none; transition: background-color 0.15s ease, color 0.15s ease;
                }
                .sig-btn:hover:not(:disabled) {
                    background: #185adb; color: #fff;
                }
                .sig-btn:active:not(:disabled) {
                    background: #0f44ab;
                }
                .sig-btn:disabled {
                    opacity: 0.4; cursor: not-allowed;
                }
                .sig-val { 
                    font-size: 11px; font-weight: bold; color: #333; 
                    width: 46px; text-align: center; flex-shrink: 0;
                    border-left: 1px solid #e2e8f0; border-right: 1px solid #e2e8f0;
                    line-height: 20px;
                }
            </style>
            <div class="sig-panel">
                <span class="sig-main-label">Significance Level (&alpha;):</span>
        `;

        const controls = [
            { name: 'sig_level', id: 'sig1', min: 0.005, max: 0.25, step: 0.005, def: 0.05, fix: 3 }
        ];

        controls.forEach(s => {
            if (ui[s.name]) {
                let initVal = (ui[s.name].value() !== null) ? parseFloat(ui[s.name].value()) : s.def;
                htmlContent += `
                    <div class="sig-row">
                        <div class="sig-stepper" id="${s.id}-control" data-name="${s.name}">
                            <button type="button" id="${s.id}-minus" class="sig-btn" ${initVal <= s.min ? 'disabled' : ''}>-</button>
                            <span id="${s.id}-display" class="sig-val">${initVal.toFixed(s.fix)}</span>
                            <button type="button" id="${s.id}-plus" class="sig-btn" ${initVal >= s.max ? 'disabled' : ''}>+</button>
                        </div>
                    </div>`;
            }
        });

        htmlContent += `</div>`;
        $element.html(htmlContent);

        // Bind events
        controls.forEach(s => {
            if (ui[s.name]) {
                const factor = Math.pow(10, s.fix);

                const updateValue = (delta) => {
                    let currentVal = (ui[s.name].value() !== null) ? parseFloat(ui[s.name].value()) : s.def;
                    let rawVal = Math.round((currentVal + delta) * factor) / factor;
                    let newVal = Math.min(s.max, Math.max(s.min, rawVal));
                    
                    $element.find(`#${s.id}-display`).text(newVal.toFixed(s.fix));
                    $element.find(`#${s.id}-minus`).prop('disabled', newVal <= s.min);
                    $element.find(`#${s.id}-plus`).prop('disabled', newVal >= s.max);
                    
                    ui[s.name].setValue(newVal);
                };

                $element.find(`#${s.id}-minus`).on('click', function() {
                    updateValue(-s.step);
                });

                $element.find(`#${s.id}-plus`).on('click', function() {
                    updateValue(s.step);
                });
            }
        });
    },
    
    // =========================================================================
    // 2b_quinquies. DYNAMIC STEPPER (Target False Discovery Rate) - Single Line
    // =========================================================================
    qstar_inputs_creating: function(ui, event) {
        if (!ui.qstar_inputs) return;
        let $element = ui.qstar_inputs.$el;

        let htmlContent = `
            <style>
                .qstar-panel { 
                    display: flex; align-items: center; gap: 10px;
                    padding: 4px 0; font-family: inherit; width: 100%; 
                    box-sizing: border-box; margin-bottom: 10px; 
                }
                .qstar-main-label {
                    font-size: 12px; font-weight: 600; color: #333; flex-shrink: 0; margin-left: 0;
                }
                .qstar-row { 
                    display: flex; align-items: center; gap: 6px;
                }
                
                /* Stepper container & buttons */
                .qstar-stepper {
                    display: inline-flex; align-items: center;
                    border: 1px solid #cbd5e1; border-radius: 4px;
                    overflow: hidden; background: #fff;
                }
                .qstar-btn {
                    background: #f8fafc; border: none; color: #334155;
                    font-size: 12px; font-weight: bold; width: 20px; height: 20px;
                    display: flex; align-items: center; justify-content: center;
                    cursor: pointer; padding: 0; line-height: 1;
                    user-select: none; transition: background-color 0.15s ease, color 0.15s ease;
                }
                .qstar-btn:hover:not(:disabled) {
                    background: #185adb; color: #fff;
                }
                .qstar-btn:active:not(:disabled) {
                    background: #0f44ab;
                }
                .qstar-btn:disabled {
                    opacity: 0.4; cursor: not-allowed;
                }
                .qstar-val { 
                    font-size: 11px; font-weight: bold; color: #333; 
                    width: 46px; text-align: center; flex-shrink: 0;
                    border-left: 1px solid #e2e8f0; border-right: 1px solid #e2e8f0;
                    line-height: 20px;
                }
            </style>
            <div class="qstar-panel">
                <span class="qstar-main-label">Target False Discovery Rate (q*):</span>
        `;

        const controls = [
            { name: 'qstar', id: 'qstar1', min: 0.005, max: 0.25, step: 0.005, def: 0.05, fix: 3 }
        ];

        controls.forEach(s => {
            if (ui[s.name]) {
                let initVal = (ui[s.name].value() !== null) ? parseFloat(ui[s.name].value()) : s.def;
                htmlContent += `
                    <div class="qstar-row">
                        <div class="qstar-stepper" id="${s.id}-control" data-name="${s.name}">
                            <button type="button" id="${s.id}-minus" class="qstar-btn" ${initVal <= s.min ? 'disabled' : ''}>-</button>
                            <span id="${s.id}-display" class="qstar-val">${initVal.toFixed(s.fix)}</span>
                            <button type="button" id="${s.id}-plus" class="qstar-btn" ${initVal >= s.max ? 'disabled' : ''}>+</button>
                        </div>
                    </div>`;
            }
        });

        htmlContent += `</div>`;
        $element.html(htmlContent);

        // Bind events
        controls.forEach(s => {
            if (ui[s.name]) {
                const factor = Math.pow(10, s.fix);

                const updateValue = (delta) => {
                    let currentVal = (ui[s.name].value() !== null) ? parseFloat(ui[s.name].value()) : s.def;
                    let rawVal = Math.round((currentVal + delta) * factor) / factor;
                    let newVal = Math.min(s.max, Math.max(s.min, rawVal));
                    
                    $element.find(`#${s.id}-display`).text(newVal.toFixed(s.fix));
                    $element.find(`#${s.id}-minus`).prop('disabled', newVal <= s.min);
                    $element.find(`#${s.id}-plus`).prop('disabled', newVal >= s.max);
                    
                    ui[s.name].setValue(newVal);
                };

                $element.find(`#${s.id}-minus`).on('click', function() {
                    updateValue(-s.step);
                });

                $element.find(`#${s.id}-plus`).on('click', function() {
                    updateValue(s.step);
                });
            }
        });
    },
    
    
    // =========================================================================
    // 2c. DYNAMIC SLIDERS (Smooth Span)
    // =========================================================================
    smooth_container_creating: function(ui, event) {
        if (!ui.smooth_span) return;
        let $element = ui.smooth_container.$el;
        const initVal = (ui.smooth_span.value() !== null) ? ui.smooth_span.value() : 0.75;

        // Uses the shared styles so it matches seamlessly
        $element.html(module.exports.getSharedSliderStyles() + `
            <div class="univ-panel">
                <div class="univ-row" style="margin-bottom: 0;">
                    <span class="univ-label">Smooth Span</span>
                    <input type="range" id="smooth-slider" class="slick-slider" min="0.2" max="5.0" step="0.05" value="${initVal}">
                    <span id="smooth-display" class="univ-val">${parseFloat(initVal).toFixed(2)}</span>
                </div>
            </div>
        `);

        $element.find('#smooth-slider').on('input', function() {
            const parsedVal = parseFloat(this.value);
            $element.find('#smooth-display').text(parsedVal.toFixed(2));
            ui.smooth_span.setValue(parsedVal);
        });
    },

    // =========================================================================
    // 3. DYNAMIC PLOT/TABLE LABELS
    // =========================================================================
    plotLabels_creating: function(ui, event) {
        module.exports.renderLabelsPanel(ui);
    },

    renderLabelsPanel: function(ui) {
        if (!ui.plotLabels) return;
        let $container = ui.plotLabels.$el;
        $container.css({ 'width': '100%', 'max-width': 'none' });
        $container.parent().css({ 'width': '100%', 'max-width': 'none' });

        let htmlContent = `<div class="univ-panel"><div style="display: flex; flex-direction: column;">`;

        const textInputs = [
            { name: 'main_title', id: 't-main', label: 'Main Title', ph: 'Type main title...' },
            { name: 'main_subtitle', id: 't-sub', label: 'Subtitle', ph: 'Type subtitle...' },
            { name: 'x_axis_text', id: 't-xaxis', label: 'X-axis Label', ph: 'Type x-axis label...' },
            { name: 'y_axis_text', id: 't-yaxis', label: 'Y-axis Label', ph: 'Type y-axis label...' },
            { name: 'legend_title', id: 't-leg', label: 'Legend Title', ph: 'Type legend title...' },
            { name: 'outcome_text', id: 't-outcome', label: 'Outcome Label', ph: 'Type outcome/s label...' },
            { name: 'groupby_text', id: 't-groupby', label: 'Group by Label', ph: 'Type group by label...' },
            { name: 'colorby_text', id: 't-colorby', label: 'Color by Label', ph: 'Type color by label...' },
            { name: 'panelby_text', id: 't-panel', label: 'Panel by Label', ph: 'Type panel by label...' },
            { name: 'margin_text', id: 't-margin', label: 'Marginals Label', ph: 'Type marginals label...' },
            { name: 'rows_text', id: 't-rows', label: 'Row Label', ph: 'Type rows label...' },
            { name: 'cols_text', id: 't-cols', label: 'Column Label', ph: 'Type columns label...' },
            { name: 'miss_text', id: 't-miss', label: 'Missing Label', ph: 'Type missing label...' }
        ];

        textInputs.forEach(t => {
            if (ui[t.name]) {
                let currentVal = ui[t.name].value() || "";
                htmlContent += `
                    <div class="univ-row">
                        <span class="univ-label">${t.label}</span>
                        <input type="text" id="${t.id}" value="${currentVal}" placeholder="${t.ph}" style="flex-grow: 1; padding: 4px 8px; border: 1px solid #ccc; border-radius: 4px; font-size: 12px; outline: none;">
                    </div>`;
            }
        });

        htmlContent += `</div></div>`;
        $container.html(htmlContent);

        // Bind events
        textInputs.forEach(t => {
            if (ui[t.name]) {
                $container.find(`#${t.id}`).on('input', function() { ui[t.name].setValue(this.value); });
            }
        });
    },
    
    // =========================================================================
    // 4a. MATRIX / CONTINGENCY TABLE INPUT
    // =========================================================================
    table_input_container_creating: function(ui, event) {
        module.exports.renderMatrixGrid(ui);
    },

    renderMatrixGrid: function(ui) {
        if (!ui.table_input_container) return;
        let $container = ui.table_input_container.$el;

        let $rowSelExisting = $container.find('#jmv-row-selector');
        let $colSelExisting = $container.find('#jmv-col-selector');

        let rows = $rowSelExisting.length ? parseInt($rowSelExisting.val()) : (ui.n_row ? (parseInt(ui.n_row.value()) || 2) : 2);
        let cols = $colSelExisting.length ? parseInt($colSelExisting.val()) : (ui.n_col ? (parseInt(ui.n_col.value()) || 2) : 2);

        let currentData = { row_labels: [], col_labels: [], matrix: [] };
        try {
            if (ui.table_json && ui.table_json.value()) {
                currentData = JSON.parse(ui.table_json.value());
                if (!$rowSelExisting.length) {
                    if (currentData.row_labels && currentData.row_labels.length) rows = currentData.row_labels.length;
                    if (currentData.col_labels && currentData.col_labels.length) cols = currentData.col_labels.length;
                }
            }
        } catch(e) {}

        if (ui.n_row) ui.n_row.setValue(rows);
        if (ui.n_col) ui.n_col.setValue(cols);

        let html = `
            <style>
                .mtx-panel { font-family: sans-serif; background: #f8fafc; border: 1px solid #cbd5e1; border-radius: 6px; padding: 14px; margin-top: 10px; width: 100%; box-sizing: border-box; }
                .mtx-title { font-size: 13px; font-weight: bold; color: #1e293b; margin-bottom: 12px; }
                .mtx-ctrl { display: flex; gap: 20px; align-items: center; margin-bottom: 14px; padding-bottom: 12px; border-bottom: 1px dashed #e2e8f0; }
                .mtx-lbl { font-size: 11px; font-weight: bold; color: #475569; text-transform: uppercase; margin-right: 6px;}
                .mtx-drop { padding: 4px 8px; font-size: 12px; border: 1px solid #cbd5e1; border-radius: 4px; outline: none; cursor: pointer; }
                .mtx-table { width: 100%; border-collapse: collapse; }
                .mtx-cell { border: 1px solid #e2e8f0; padding: 4px; background: white; text-align: center; }
                .mtx-head { background: #f1f5f9; font-weight: bold; font-size: 11px; color: #475569; }
                .mtx-input { width: 100%; border: none; outline: none; font-size: 12px; padding: 4px; box-sizing: border-box; text-align: center; background: transparent; }
                .mtx-btn-row { display: flex; justify-content: flex-end; margin-top: 14px; gap: 10px; }
                .btn-prim { background: #185adb; color: white; border: none; padding: 6px 16px; font-size: 11px; font-weight: bold; text-transform: uppercase; border-radius: 4px; cursor: pointer; }
                .btn-sec { background: white; color: #64748b; border: 1px solid #cbd5e1; padding: 6px 16px; font-size: 11px; font-weight: bold; text-transform: uppercase; border-radius: 4px; cursor: pointer; }
            </style>
            <div class="mtx-panel">
                <div class="mtx-title">Manual Data Input Settings</div>
                <div class="mtx-ctrl">
                    <div><span class="mtx-lbl">Rows</span><select id="jmv-row-selector" class="mtx-drop"></select></div>
                    <div><span class="mtx-lbl">Columns</span><select id="jmv-col-selector" class="mtx-drop"></select></div>
                </div>
                <table class="mtx-table">
                    <thead><tr><th class="mtx-cell mtx-head" style="width:100px;">Labels</th>
        `;

        for (let c = 0; c < cols; c++) {
            let colVal = (currentData.col_labels && currentData.col_labels[c]) || `Column ${c + 1}`;
            html += `<th class="mtx-cell mtx-head"><input type="text" class="mtx-input col-label-input" data-col="${c}" value="${colVal}" style="font-weight:bold;"></th>`;
        }
        html += `</tr></thead><tbody>`;

        for (let r = 0; r < rows; r++) {
            let rowVal = (currentData.row_labels && currentData.row_labels[r]) || `Row ${r + 1}`;
            html += `<tr><td class="mtx-cell" style="background:#f8fafc;"><input type="text" class="mtx-input row-label-input" data-row="${r}" value="${rowVal}" style="font-weight:bold;text-align:left;"></td>`;
            for (let c = 0; c < cols; c++) {
                let cellVal = (currentData.matrix && currentData.matrix[r] && currentData.matrix[r][c] !== undefined) ? currentData.matrix[r][c] : 0;
                html += `<td class="mtx-cell"><input type="number" class="mtx-input data-cell-input" data-row="${r}" data-col="${c}" value="${cellVal}"></td>`;
            }
            html += `</tr>`;
        }
        
        html += `</tbody></table>
            <div class="mtx-btn-row">
                <button id="jmv-btn-reset-table" class="btn-sec">Reset</button>
                <button id="jmv-btn-update-plot" class="btn-prim">Update Data</button>
            </div>
        </div>`;
        $container.html(html);

        let $rowSel = $container.find('#jmv-row-selector');
        let $colSel = $container.find('#jmv-col-selector');
        for (let i = 1; i <= 10; i++) {
            $rowSel.append(`<option value="${i}" ${i === rows ? 'selected' : ''}>${i}</option>`);
            $colSel.append(`<option value="${i}" ${i === cols ? 'selected' : ''}>${i}</option>`);
        }

        const triggerUpdate = function() {
            if (ui.n_row) ui.n_row.setValue(parseInt($rowSel.val()));
            if (ui.n_col) ui.n_col.setValue(parseInt($colSel.val()));
            module.exports.saveMatrixData(ui);
            module.exports.renderMatrixGrid(ui);
        };

        $rowSel.on('change', triggerUpdate);
        $colSel.on('change', triggerUpdate);
        $container.find('#jmv-btn-update-plot').on('click', () => module.exports.saveMatrixData(ui));
        $container.find('#jmv-btn-reset-table').on('click', function() {
            if (ui.n_row) ui.n_row.setValue(2);
            if (ui.n_col) ui.n_col.setValue(2);
            if (ui.table_json) ui.table_json.setValue('');
            setTimeout(() => { module.exports.renderMatrixGrid(ui); }, 50);
        });

        module.exports.saveMatrixData(ui);
    },

    saveMatrixData: function(ui) {
        if (!ui.table_input_container || !ui.table_json) return;
        let $container = ui.table_input_container.$el;
        let rows = parseInt($container.find('#jmv-row-selector').val());
        let cols = parseInt($container.find('#jmv-col-selector').val());
        let tableData = { row_labels: [], col_labels: [], matrix: [] };

        for (let r = 0; r < rows; r++) tableData.row_labels.push($container.find(`.row-label-input[data-row="${r}"]`).val() || `Row ${r + 1}`);
        for (let c = 0; c < cols; c++) tableData.col_labels.push($container.find(`.col-label-input[data-col="${c}"]`).val() || `Column ${c + 1}`);

        for (let r = 0; r < rows; r++) {
            let rowArray = [];
            for (let c = 0; c < cols; c++) {
                let val = parseFloat($container.find(`.data-cell-input[data-row="${r}"][data-col="${c}"]`).val());
                rowArray.push(isNaN(val) ? 0 : val);
            }
            tableData.matrix.push(rowArray);
        }
        ui.table_json.setValue(JSON.stringify(tableData));
    },

    // =========================================================================
    // 4b. MANUAL SUMMARY DATA INPUT (N, Mean, SD)
    // =========================================================================
    summary_input_container_creating: function(ui, event) {
        module.exports.renderSummaryInput(ui);
    },

    renderSummaryInput: function(ui) {
        if (!ui.summary_input_container) return;
        let $container = ui.summary_input_container.$el;

        let nVal = (ui.summ_n && ui.summ_n.value() !== null) ? ui.summ_n.value() : 100;
        let meanVal = (ui.summ_mean && ui.summ_mean.value() !== null) ? ui.summ_mean.value() : 50;
        let sdVal = (ui.summ_sd && ui.summ_sd.value() !== null) ? ui.summ_sd.value() : 20;

        let htmlContent = `
            <style>
                .sum-panel { 
                    font-family: sans-serif; 
                    background: #f8fafc; 
                    border: 1px solid #cbd5e1; 
                    border-radius: 6px; 
                    padding: 10px 12px; 
                    margin-top: 10px; 
                    width: fit-content; 
                    max-width: 210px; 
                    box-sizing: border-box; 
                }
                .sum-title { 
                    font-size: 12px; 
                    font-weight: bold; 
                    color: #1e293b; 
                    margin-bottom: 8px; 
                    white-space: nowrap; 
                }
                .sum-row { 
                    display: flex; 
                    align-items: center; 
                    justify-content: flex-start; 
                    background: white; 
                    padding: 4px 8px; 
                    border: 1px solid #e2e8f0; 
                    border-radius: 4px; 
                    gap: 8px; 
                    box-sizing: border-box; 
                    margin-bottom: 5px; 
                }
                .sum-row:last-child { margin-bottom: 0; }
                .sum-label { 
                    font-size: 11px; 
                    font-weight: bold; 
                    color: #475569; 
                    width: 38px; 
                    text-align: right; 
                    flex-shrink: 0; 
                }
                .sum-input { 
                    width: 65px; 
                    flex-grow: 0; 
                    padding: 3px 6px; 
                    border: 1px solid #cbd5e1; 
                    border-radius: 4px; 
                    font-size: 12px; 
                    outline: none; 
                    text-align: center; 
                }
            </style>
            <div class="sum-panel">
                <div class="sum-title">Summary Statistics Input</div>
                <div class="sum-row">
                    <span class="sum-label">N</span>
                    <input type="number" id="jmv-summ-n" class="sum-input" min="1" step="1" value="${nVal}">
                </div>
                <div class="sum-row">
                    <span class="sum-label">Mean</span>
                    <input type="number" id="jmv-summ-mean" class="sum-input" step="any" value="${meanVal}">
                </div>
                <div class="sum-row">
                    <span class="sum-label">SD</span>
                    <input type="number" id="jmv-summ-sd" class="sum-input" min="0" step="any" value="${sdVal}">
                </div>
            </div>
        `;

        $container.html(htmlContent);

        // Bind events to update Jamovi options
        $container.find('#jmv-summ-n').on('input', function() {
            if (ui.summ_n) ui.summ_n.setValue(parseInt(this.value) || 0);
        });
        $container.find('#jmv-summ-mean').on('input', function() {
            if (ui.summ_mean) ui.summ_mean.setValue(parseFloat(this.value) || 0);
        });
        $container.find('#jmv-summ-sd').on('input', function() {
            if (ui.summ_sd) ui.summ_sd.setValue(parseFloat(this.value) || 0);
        });
    },
    
    // =========================================================================
    // 4c. MANUAL SUMMARY DATA INPUT (Two Groups: N, Mean, SD)
    // =========================================================================
    summary_2g_input_container_creating: function(ui, event) {
        module.exports.renderSummary2GInput(ui);
    },

    renderSummary2GInput: function(ui) {
        if (!ui.summary_2g_input_container) return;
        let $container = ui.summary_2g_input_container.$el;

        let n1Val = (ui.summ1_n && ui.summ1_n.value() !== null) ? ui.summ1_n.value() : 100;
        let mean1Val = (ui.summ1_mean && ui.summ1_mean.value() !== null) ? ui.summ1_mean.value() : 50;
        let sd1Val = (ui.summ1_sd && ui.summ1_sd.value() !== null) ? ui.summ1_sd.value() : 20;

        let n2Val = (ui.summ2_n && ui.summ2_n.value() !== null) ? ui.summ2_n.value() : 100;
        let mean2Val = (ui.summ2_mean && ui.summ2_mean.value() !== null) ? ui.summ2_mean.value() : 50;
        let sd2Val = (ui.summ2_sd && ui.summ2_sd.value() !== null) ? ui.summ2_sd.value() : 20;

        let htmlContent = `
            <style>
                .sum2g-panel { 
                    font-family: sans-serif; 
                    background: #f8fafc; 
                    border: 1px solid #cbd5e1; 
                    border-radius: 6px; 
                    padding: 10px 12px; 
                    margin-top: 10px; 
                    width: fit-content; 
                    max-width: 320px; 
                    box-sizing: border-box; 
                }
                .sum2g-title { 
                    font-size: 12px; 
                    font-weight: bold; 
                    color: #1e293b; 
                    margin-bottom: 10px; 
                    white-space: nowrap; 
                    text-align: center;
                }
                .sum2g-header {
                    display: flex;
                    align-items: center;
                    margin-bottom: 4px;
                    padding: 0 8px;
                }
                .sum2g-header-empty {
                    width: 38px;
                    flex-shrink: 0;
                    margin-right: 8px;
                }
                .sum2g-header-label {
                    font-size: 11px;
                    font-weight: bold;
                    color: #475569;
                    width: 65px;
                    text-align: center;
                    margin-right: 8px;
                }
                .sum2g-header-label:last-child { margin-right: 0; }
                .sum2g-row { 
                    display: flex; 
                    align-items: center; 
                    justify-content: flex-start; 
                    background: white; 
                    padding: 4px 8px; 
                    border: 1px solid #e2e8f0; 
                    border-radius: 4px; 
                    gap: 8px; 
                    box-sizing: border-box; 
                    margin-bottom: 5px; 
                }
                .sum2g-row:last-child { margin-bottom: 0; }
                .sum2g-label { 
                    font-size: 11px; 
                    font-weight: bold; 
                    color: #475569; 
                    width: 38px; 
                    text-align: right; 
                    flex-shrink: 0; 
                }
                .sum2g-input { 
                    width: 65px; 
                    flex-grow: 0; 
                    padding: 3px 6px; 
                    border: 1px solid #cbd5e1; 
                    border-radius: 4px; 
                    font-size: 12px; 
                    outline: none; 
                    text-align: center; 
                }
            </style>
            <div class="sum2g-panel">
                <div class="sum2g-title">Summary Statistics Input</div>
                <div class="sum2g-header">
                    <div class="sum2g-header-empty"></div>
                    <div class="sum2g-header-label">Group 1</div>
                    <div class="sum2g-header-label">Group 2</div>
                </div>
                <div class="sum2g-row">
                    <span class="sum2g-label">N</span>
                    <input type="number" id="jmv-summ1-n" class="sum2g-input" min="1" step="1" value="${n1Val}">
                    <input type="number" id="jmv-summ2-n" class="sum2g-input" min="1" step="1" value="${n2Val}">
                </div>
                <div class="sum2g-row">
                    <span class="sum2g-label">Mean</span>
                    <input type="number" id="jmv-summ1-mean" class="sum2g-input" step="any" value="${mean1Val}">
                    <input type="number" id="jmv-summ2-mean" class="sum2g-input" step="any" value="${mean2Val}">
                </div>
                <div class="sum2g-row">
                    <span class="sum2g-label">SD</span>
                    <input type="number" id="jmv-summ1-sd" class="sum2g-input" min="0" step="any" value="${sd1Val}">
                    <input type="number" id="jmv-summ2-sd" class="sum2g-input" min="0" step="any" value="${sd2Val}">
                </div>
            </div>
        `;

        $container.html(htmlContent);

        // Bind events
        $container.find('#jmv-summ1-n').on('input', function() { if (ui.summ1_n) ui.summ1_n.setValue(parseInt(this.value) || 0); });
        $container.find('#jmv-summ1-mean').on('input', function() { if (ui.summ1_mean) ui.summ1_mean.setValue(parseFloat(this.value) || 0); });
        $container.find('#jmv-summ1-sd').on('input', function() { if (ui.summ1_sd) ui.summ1_sd.setValue(parseFloat(this.value) || 0); });

        $container.find('#jmv-summ2-n').on('input', function() { if (ui.summ2_n) ui.summ2_n.setValue(parseInt(this.value) || 0); });
        $container.find('#jmv-summ2-mean').on('input', function() { if (ui.summ2_mean) ui.summ2_mean.setValue(parseFloat(this.value) || 0); });
        $container.find('#jmv-summ2-sd').on('input', function() { if (ui.summ2_sd) ui.summ2_sd.setValue(parseFloat(this.value) || 0); });
    },
    
    // =========================================================================
    // 4d. MANUAL SUMMARY DATA INPUT FOR PROPORTION (Categorical: Events x, Trials n)
    // =========================================================================
    summary_p_input_container_creating: function(ui, event) {
        module.exports.renderSummaryPInput(ui);
    },

    renderSummaryPInput: function(ui) {
        if (!ui.summary_p_input_container) return;
        let $container = ui.summary_p_input_container.$el;

        let xVal = (ui.summ_p_x && ui.summ_p_x.value() !== null) ? ui.summ_p_x.value() : 40;
        let nVal = (ui.summ_p_n && ui.summ_p_n.value() !== null) ? ui.summ_p_n.value() : 100;

        let htmlContent = `
            <style>
                .summp-panel { 
                    font-family: sans-serif; 
                    background: #f8fafc; 
                    border: 1px solid #cbd5e1; 
                    border-radius: 6px; 
                    padding: 10px 12px; 
                    margin-top: 10px; 
                    width: fit-content; 
                    max-width: 210px; 
                    box-sizing: border-box; 
                }
                .summp-title { 
                    font-size: 12px; 
                    font-weight: bold; 
                    color: #1e293b; 
                    margin-bottom: 8px; 
                    white-space: nowrap; 
                }
                .summp-row { 
                    display: flex; 
                    align-items: center; 
                    justify-content: flex-start; 
                    background: white; 
                    padding: 4px 8px; 
                    border: 1px solid #e2e8f0; 
                    border-radius: 4px; 
                    gap: 8px; 
                    box-sizing: border-box; 
                    margin-bottom: 5px; 
                }
                .summp-row:last-child { margin-bottom: 0; }
                .summp-label { 
                    font-size: 11px; 
                    font-weight: bold; 
                    color: #475569; 
                    width: 42px; 
                    text-align: right; 
                    flex-shrink: 0; 
                }
                .summp-input { 
                    width: 65px; 
                    flex-grow: 0; 
                    padding: 3px 6px; 
                    border: 1px solid #cbd5e1; 
                    border-radius: 4px; 
                    font-size: 12px; 
                    outline: none; 
                    text-align: center; 
                }
            </style>
            <div class="summp-panel">
                <div class="summp-title">Summary Statistics Input</div>
                <div class="summp-row">
                    <span class="summp-label">Events</span>
                    <input type="number" id="jmv-summp-x" class="summp-input" min="0" step="1" value="${xVal}">
                </div>
                <div class="summp-row">
                    <span class="summp-label">Trials</span>
                    <input type="number" id="jmv-summp-n" class="summp-input" min="1" step="1" value="${nVal}">
                </div>
            </div>
        `;

        $container.html(htmlContent);

        // Bind events to update Jamovi options
        $container.find('#jmv-summp-x').on('input', function() {
            if (ui.summ_p_x) ui.summ_p_x.setValue(parseInt(this.value) || 0);
        });
        $container.find('#jmv-summp-n').on('input', function() {
            if (ui.summ_p_n) ui.summ_p_n.setValue(parseInt(this.value) || 1);
        });
    },
    
    // =========================================================================
    // 4e. MANUAL SUMMARY DATA INPUT FOR PROPORTION (Two Groups: Events x, Trials n)
    // =========================================================================
    summary_p_2g_input_container_creating: function(ui, event) {
        module.exports.renderSummaryP2GInput(ui);
    },

    renderSummaryP2GInput: function(ui) {
        if (!ui.summary_p_2g_input_container) return;
        let $container = ui.summary_p_2g_input_container.$el;

        let x1Val = (ui.summ_p1_x && ui.summ_p1_x.value() !== null) ? ui.summ_p1_x.value() : 40;
        let n1Val = (ui.summ_p1_n && ui.summ_p1_n.value() !== null) ? ui.summ_p1_n.value() : 100;
        let x2Val = (ui.summ_p2_x && ui.summ_p2_x.value() !== null) ? ui.summ_p2_x.value() : 50;
        let n2Val = (ui.summ_p2_n && ui.summ_p2_n.value() !== null) ? ui.summ_p2_n.value() : 100;

        let htmlContent = `
            <style>
                .sum2gp-panel { 
                    font-family: sans-serif; 
                    background: #f8fafc; 
                    border: 1px solid #cbd5e1; 
                    border-radius: 6px; 
                    padding: 10px 12px; 
                    margin-top: 10px; 
                    width: fit-content; 
                    max-width: 320px; 
                    box-sizing: border-box; 
                }
                .sum2gp-title { 
                    font-size: 12px; 
                    font-weight: bold; 
                    color: #1e293b; 
                    margin-bottom: 10px; 
                    white-space: nowrap; 
                    text-align: center;
                }
                .sum2gp-header {
                    display: flex;
                    align-items: center;
                    margin-bottom: 4px;
                    padding: 0 8px;
                }
                .sum2gp-header-empty {
                    width: 42px;
                    flex-shrink: 0;
                    margin-right: 8px;
                }
                .sum2gp-header-label {
                    font-size: 11px;
                    font-weight: bold;
                    color: #475569;
                    width: 65px;
                    text-align: center;
                    margin-right: 8px;
                }
                .sum2gp-header-label:last-child { margin-right: 0; }
                .sum2gp-row { 
                    display: flex; 
                    align-items: center; 
                    justify-content: flex-start; 
                    background: white; 
                    padding: 4px 8px; 
                    border: 1px solid #e2e8f0; 
                    border-radius: 4px; 
                    gap: 8px; 
                    box-sizing: border-box; 
                    margin-bottom: 5px; 
                }
                .sum2gp-row:last-child { margin-bottom: 0; }
                .sum2gp-label { 
                    font-size: 11px; 
                    font-weight: bold; 
                    color: #475569; 
                    width: 42px; 
                    text-align: right; 
                    flex-shrink: 0; 
                }
                .sum2gp-input { 
                    width: 65px; 
                    flex-grow: 0; 
                    padding: 3px 6px; 
                    border: 1px solid #cbd5e1; 
                    border-radius: 4px; 
                    font-size: 12px; 
                    outline: none; 
                    text-align: center; 
                }
            </style>
            <div class="sum2gp-panel">
                <div class="sum2gp-title">Summary Statistics Input</div>
                <div class="sum2gp-header">
                    <div class="sum2gp-header-empty"></div>
                    <div class="sum2gp-header-label">Group 1</div>
                    <div class="sum2gp-header-label">Group 2</div>
                </div>
                <div class="sum2gp-row">
                    <span class="sum2gp-label">Events</span>
                    <input type="number" id="jmv-summp1-x" class="sum2gp-input" min="0" step="1" value="${x1Val}">
                    <input type="number" id="jmv-summp2-x" class="sum2gp-input" min="0" step="1" value="${x2Val}">
                </div>
                <div class="sum2gp-row">
                    <span class="sum2gp-label">Trials</span>
                    <input type="number" id="jmv-summp1-n" class="sum2gp-input" min="1" step="1" value="${n1Val}">
                    <input type="number" id="jmv-summp2-n" class="sum2gp-input" min="1" step="1" value="${n2Val}">
                </div>
            </div>
        `;

        $container.html(htmlContent);

        // Bind events to update Jamovi options
        $container.find('#jmv-summp1-x').on('input', function() { if (ui.summ_p1_x) ui.summ_p1_x.setValue(parseInt(this.value) || 0); });
        $container.find('#jmv-summp1-n').on('input', function() { if (ui.summ_p1_n) ui.summ_p1_n.setValue(parseInt(this.value) || 1); });
        $container.find('#jmv-summp2-x').on('input', function() { if (ui.summ_p2_x) ui.summ_p2_x.setValue(parseInt(this.value) || 0); });
        $container.find('#jmv-summp2-n').on('input', function() { if (ui.summ_p2_n) ui.summ_p2_n.setValue(parseInt(this.value) || 1); });
    },

    // =========================================================================
    // 4f. 2x2 CONTINGENCY TABLE INPUT
    // =========================================================================
    tableControl_creating: function(ui, event) {
        module.exports.renderTablePanel(ui);
    },

    renderTablePanel: function(ui) {
        let $container = ui.tableControl.$el;

        if (!ui.tableSpecs) {
            $container.html(`
                <div style="width: 100%; box-sizing: border-box; padding: 15px; border: 1px solid #ffcccc; color: #990000; border-radius: 4px; text-align: center; font-weight: bold; font-size: 13px;">
                    Error: 'tableSpecs' option is missing from your .a.yaml!
                </div>
            `);
            module.exports.fitCardToPanel($container);
            return;
        }

        const specs = module.exports.getParsedSpecs(ui);

        let html = `
            <div style="width: 100%; box-sizing: border-box; padding: 12px; border: 1px solid #dcdcdc; background-color: #f9f9f9; border-radius: 6px; font-family: sans-serif; margin-bottom: 10px;">
                <div style="display: flex; justify-content: space-between; align-items: center; margin-bottom: 10px;">
                    <span style="font-weight: bold; color: #333; font-size: 14px;">2×2 Contingency Table Counts</span>
                    <button type="button" class="twobytwo-reset-btn" style="border: 1px solid #ccc; background: #fff; color: #444; padding: 4px 10px; border-radius: 4px; cursor: pointer; font-size: 12px; font-weight: 600;">
                        Clear Counts
                    </button>
                </div>

                <table style="border-collapse: collapse; table-layout: fixed; width: 100%; text-align: center; background: white; font-size: 14px;">
                    <thead>
                        <tr>
                            <th rowspan="2" style="border: 1px solid #ddd; padding: 7px; background: #f1f1f1; color: #444; width: 32%; font-size: 13px;">Exposure / Test</th>
                            <th colspan="2" style="border: 1px solid #ddd; padding: 7px; background: #f1f1f1; color: #333; font-weight: bold; font-size: 13px;">Outcome / Condition</th>
                            <th rowspan="2" style="border: 1px solid #ddd; padding: 7px; background: #f1f1f1; color: #333; width: 16%; font-size: 13px;">Total</th>
                        </tr>
                        <tr>
                            <th style="border: 1px solid #ddd; padding: 6px; background: #f8f9fa; color: #444; width: 26%;">
                                <input type="text" class="twobytwo-label-input" data-key="col1" value="${module.exports.escapeHtml(specs.col1)}" style="width: 100%; box-sizing: border-box; border: 1px solid transparent; background: transparent; text-align: center; font-weight: 600; font-size: 13px; color: #333;" title="Click to edit column label">
                            </th>
                            <th style="border: 1px solid #ddd; padding: 6px; background: #f8f9fa; color: #444; width: 26%;">
                                <input type="text" class="twobytwo-label-input" data-key="col2" value="${module.exports.escapeHtml(specs.col2)}" style="width: 100%; box-sizing: border-box; border: 1px solid transparent; background: transparent; text-align: center; font-weight: 600; font-size: 13px; color: #333;" title="Click to edit column label">
                            </th>
                        </tr>
                    </thead>
                    <tbody>
                        <tr>
                            <td style="border: 1px solid #ddd; padding: 6px; background: #f8f9fa; text-align: left;">
                                <input type="text" class="twobytwo-label-input" data-key="row1" value="${module.exports.escapeHtml(specs.row1)}" style="width: 100%; box-sizing: border-box; border: 1px solid transparent; background: transparent; text-align: left; font-weight: 600; font-size: 13px; color: #333;" title="Click to edit row label">
                            </td>
                            <td style="border: 1px solid #ddd; padding: 6px;">
                                <div style="display: flex; align-items: center; justify-content: center; gap: 5px; width: 100%;">
                                    <span style="font-size: 13px; font-weight: bold; color: #666; white-space: nowrap; flex-shrink: 0;">a =</span>
                                    <input type="number" min="0" step="1" class="twobytwo-cell-input basic-text-box" data-cell="a" value="${specs.a}" style="flex: 1; min-width: 0; width: 100%; box-sizing: border-box; padding: 5px 6px; border: 1px solid #ccc; border-radius: 4px; font-size: 14px; text-align: right; background: white; color: #333;">
                                </div>
                            </td>
                            <td style="border: 1px solid #ddd; padding: 6px;">
                                <div style="display: flex; align-items: center; justify-content: center; gap: 5px; width: 100%;">
                                    <span style="font-size: 13px; font-weight: bold; color: #666; white-space: nowrap; flex-shrink: 0;">b =</span>
                                    <input type="number" min="0" step="1" class="twobytwo-cell-input basic-text-box" data-cell="b" value="${specs.b}" style="flex: 1; min-width: 0; width: 100%; box-sizing: border-box; padding: 5px 6px; border: 1px solid #ccc; border-radius: 4px; font-size: 14px; text-align: right; background: white; color: #333;">
                                </div>
                            </td>
                            <td class="twobytwo-total-r1" style="border: 1px solid #ddd; padding: 7px; background: #f1f1f1; font-weight: bold; font-size: 14px; color: #333;">0</td>
                        </tr>
                        <tr>
                            <td style="border: 1px solid #ddd; padding: 6px; background: #f8f9fa; text-align: left;">
                                <input type="text" class="twobytwo-label-input" data-key="row2" value="${module.exports.escapeHtml(specs.row2)}" style="width: 100%; box-sizing: border-box; border: 1px solid transparent; background: transparent; text-align: left; font-weight: 600; font-size: 13px; color: #333;" title="Click to edit row label">
                            </td>
                            <td style="border: 1px solid #ddd; padding: 6px;">
                                <div style="display: flex; align-items: center; justify-content: center; gap: 5px; width: 100%;">
                                    <span style="font-size: 13px; font-weight: bold; color: #666; white-space: nowrap; flex-shrink: 0;">c =</span>
                                    <input type="number" min="0" step="1" class="twobytwo-cell-input basic-text-box" data-cell="c" value="${specs.c}" style="flex: 1; min-width: 0; width: 100%; box-sizing: border-box; padding: 5px 6px; border: 1px solid #ccc; border-radius: 4px; font-size: 14px; text-align: right; background: white; color: #333;">
                                </div>
                            </td>
                            <td style="border: 1px solid #ddd; padding: 6px;">
                                <div style="display: flex; align-items: center; justify-content: center; gap: 5px; width: 100%;">
                                    <span style="font-size: 13px; font-weight: bold; color: #666; white-space: nowrap; flex-shrink: 0;">d =</span>
                                    <input type="number" min="0" step="1" class="twobytwo-cell-input basic-text-box" data-cell="d" value="${specs.d}" style="flex: 1; min-width: 0; width: 100%; box-sizing: border-box; padding: 5px 6px; border: 1px solid #ccc; border-radius: 4px; font-size: 14px; text-align: right; background: white; color: #333;">
                                </div>
                            </td>
                            <td class="twobytwo-total-r2" style="border: 1px solid #ddd; padding: 7px; background: #f1f1f1; font-weight: bold; font-size: 14px; color: #333;">0</td>
                        </tr>
                    </tbody>
                    <tfoot>
                        <tr>
                            <th style="border: 1px solid #ddd; padding: 7px; background: #f1f1f1; text-align: left; font-size: 13px; color: #333;">Total</th>
                            <td class="twobytwo-total-c1" style="border: 1px solid #ddd; padding: 7px; background: #f1f1f1; font-weight: bold; font-size: 14px; color: #333;">0</td>
                            <td class="twobytwo-total-c2" style="border: 1px solid #ddd; padding: 7px; background: #f1f1f1; font-weight: bold; font-size: 14px; color: #333;">0</td>
                            <td class="twobytwo-total-grand" style="border: 1px solid #ddd; padding: 7px; background: #eef4f8; font-weight: bold; font-size: 14px; color: #007bff;">0</td>
                        </tr>
                    </tfoot>
                </table>
            </div>
        `;

        $container.html(html);
        module.exports.fitCardToPanel($container);

        // Compute initial totals from persisted specs
        module.exports.recalculateTotals($container, specs);

        // --- REALTIME EVENT MONITORS ---
        $container.find('.twobytwo-cell-input').on('input change', function() {
            const cellKey = this.getAttribute('data-cell');
            const val = this.value.trim();
            const updatedSpecs = module.exports.updateCellSpec(ui, cellKey, val);
            module.exports.recalculateTotals($container, updatedSpecs);
        });

        $container.find('.twobytwo-label-input').on('change', function() {
            const labelKey = this.getAttribute('data-key');
            const val = this.value.trim();
            module.exports.updateCellSpec(ui, labelKey, val);
        });

        $container.find('.twobytwo-reset-btn').on('click', function() {
            module.exports.resetTableSpecs(ui);
        });
    },

    getParsedSpecs: function(ui) {
        const defaults = {
            a: "",
            b: "",
            c: "",
            d: "",
            row1: "Exposed / Test (+)",
            row2: "Unexposed / Test (−)",
            col1: "Disease (+)",
            col2: "Disease (−)"
        };
        try {
            const raw = ui.tableSpecs.getValue();
            if (raw) {
                return Object.assign(defaults, JSON.parse(raw));
            }
        } catch (e) {}
        return defaults;
    },

    updateCellSpec: function(ui, key, value) {
        if (!ui.tableSpecs) return {};
        const specs = module.exports.getParsedSpecs(ui);
        specs[key] = value;
        ui.tableSpecs.setValue(JSON.stringify(specs));
        return specs;
    },

    resetTableSpecs: function(ui) {
        if (!ui.tableSpecs) return;
        const specs = module.exports.getParsedSpecs(ui);
        specs.a = "";
        specs.b = "";
        specs.c = "";
        specs.d = "";
        ui.tableSpecs.setValue(JSON.stringify(specs));
        module.exports.renderTablePanel(ui);
    },

    recalculateTotals: function($container, specs) {
        const a = specs.a === "" ? 0 : parseFloat(specs.a);
        const b = specs.b === "" ? 0 : parseFloat(specs.b);
        const c = specs.c === "" ? 0 : parseFloat(specs.c);
        const d = specs.d === "" ? 0 : parseFloat(specs.d);

        const r1 = (isNaN(a) ? 0 : a) + (isNaN(b) ? 0 : b);
        const r2 = (isNaN(c) ? 0 : c) + (isNaN(d) ? 0 : d);
        const c1 = (isNaN(a) ? 0 : a) + (isNaN(c) ? 0 : c);
        const c2 = (isNaN(b) ? 0 : b) + (isNaN(d) ? 0 : d);
        const grand = r1 + r2;

        $container.find('.twobytwo-total-r1').text(r1.toLocaleString());
        $container.find('.twobytwo-total-r2').text(r2.toLocaleString());
        $container.find('.twobytwo-total-c1').text(c1.toLocaleString());
        $container.find('.twobytwo-total-c2').text(c2.toLocaleString());
        $container.find('.twobytwo-total-grand').text(grand.toLocaleString());
    },

    escapeHtml: function(str) {
        return String(str || '')
            .replace(/&/g, '&amp;')
            .replace(/"/g, '&quot;')
            .replace(/</g, '&lt;')
            .replace(/>/g, '&gt;');
    },

    // =========================================================================
    // 5. REGRESSION: INITIALIZATION & EVENT HOOKS
    // =========================================================================
    interactionsControl_creating: function(ui, event) {
        module.exports.renderMatrix(ui);
    },

    predictionControl_creating: function(ui, event) {
        module.exports.renderPredictionPanel(ui, this);
    },
    
    coxPredictionControl_creating: function(ui, event) {
        module.exports.renderCoxPredictionPanel(ui, this);
    },
    
    refLevelsControl_creating: function(ui, event) {
        module.exports.renderRefLevelsPanel(ui, this);
    },
    
    plotControl_creating: function(ui, event) {
        module.exports.renderPlotPanel(ui, this);
    },

    coxPlotControl_creating: function(ui, event) {
        module.exports.renderCoxPlotPanel(ui, this);
    },

    factors_changed: function(ui, event) {
        const validVars = ui.factors.getValue() || [];
        const isCox = Boolean(ui.coxPredictionControl && ui.coxPredictionControl.$el);

        // --- STEP A: Sync Interaction Matrix Formula Terms ---
        let terms = ui.modelTerms.getValue() || [];
        let cleanTerms = terms.filter(term => 
            term.every(v => validVars.includes(v))
        );
        
        validVars.forEach(v => {
            const mainEffectExists = cleanTerms.some(t => t.length === 1 && t[0] === v);
            if (!mainEffectExists) {
                cleanTerms.push([v]);
            }
        });
        ui.modelTerms.setValue(cleanTerms.map(t => [...t]));

        // --- STEP B: Sync Prediction Inputs (Pruning Ghost Elements) ---
        if (ui.predictionSpecs) {
            let currentSpecs = {};
            try {
                const rawSpecs = ui.predictionSpecs.getValue();
                if (rawSpecs) currentSpecs = JSON.parse(rawSpecs);
            } catch(e) {
                currentSpecs = {};
            }

            let needsPruneFlush = false;
            Object.keys(currentSpecs).forEach(k => {
                if (isCox && k === 'time') return; // Preserve Time input in Cox PH
                if (!validVars.includes(k)) {
                    delete currentSpecs[k];
                    needsPruneFlush = true;
                }
            });

            if (needsPruneFlush || (!isCox && validVars.length === 0)) {
                const nextSpecs = Object.keys(currentSpecs).length === 0 ? '{}' : JSON.stringify(currentSpecs);
                setTimeout(() => {
                    ui.predictionSpecs.setValue(nextSpecs);
                }, 0);
            }
        }

        // --- STEP C: Refresh Visual Panels Natively ---
        if (ui.interactionsControl && ui.interactionsControl.$el) module.exports.renderMatrix(ui);
        if (ui.predictionControl && ui.predictionControl.$el) module.exports.renderPredictionPanel(ui, this);
        if (ui.coxPredictionControl && ui.coxPredictionControl.$el) module.exports.renderCoxPredictionPanel(ui, this);
        if (ui.refLevelsControl && ui.refLevelsControl.$el) module.exports.renderRefLevelsPanel(ui, this);
        if (ui.plotControl && ui.plotControl.$el) module.exports.renderPlotPanel(ui, this);
        if (ui.coxPlotControl && ui.coxPlotControl.$el) module.exports.renderCoxPlotPanel(ui, this);
    },

    fitCardToPanel: function($container) {
        if (!$container || !$container.length) return;
        const el = $container[0];
        if (!el) return;

        const card = el.firstElementChild;
        if (!card) return;

        const rect = el.getBoundingClientRect();

        // Match the exact right edge of jamovi's native CollapseBox header bar
        const refHeader = document.querySelector('.silky-collapse-box-header, .silky-layout-header');
        const targetRight = refHeader
            ? refHeader.getBoundingClientRect().right
            : (document.documentElement.clientWidth - 48);

        if (rect.left > 0 && targetRight > rect.left + 120) {
            const exactWidth = Math.floor(targetRight - rect.left);
            card.style.setProperty('width', exactWidth + 'px', 'important');
            card.style.setProperty('max-width', exactWidth + 'px', 'important');
            card.style.setProperty('box-sizing', 'border-box', 'important');
        }
    },
    
    // =========================================================================
    // 6. REGRESSION PANEL ENGINE A: INTERACTION MATRIX
    // =========================================================================
    renderMatrix: function(ui) {
        let $container = ui.interactionsControl.$el;
        const variables = ui.factors.getValue() || [];

        if (variables.length < 2) {
            $container.html(`
                <div style="width: 100%; box-sizing: border-box; padding: 15px; border: 1px solid #ccc; background: #fafafa; border-radius: 4px; color: #666; font-style: italic; text-align: center;">
                    Add at least 2 variables to the 'Independent Variables(s)' box to build interactions.
                </div>
            `);
            return;
        }

        const currentTerms = ui.modelTerms.getValue() || [];

        // Section A: 2-Way Matrix Build
        let tableHtml = `
            <div style="width: 100%; box-sizing: border-box; padding: 12px; border: 1px solid #dcdcdc; background-color: #f9f9f9; border-radius: 6px; font-family: sans-serif; margin-bottom: 15px;">
                <p style="margin: 0 0 10px 0; font-weight: bold; color: #333;">2-Way Interaction Matrix</p>
                <table style="border-collapse: collapse; width: 100%; text-align: center; background: white; margin-bottom: 15px;">
                    <thead>
                        <tr>
                            <th style="border: 1px solid #ddd; padding: 6px; background: #f1f1f1;"></th>
        `;

        variables.forEach(v => {
            tableHtml += `<th style="border: 1px solid #ddd; padding: 6px; background: #f1f1f1; font-weight: 600; font-size: 12px;">${v}</th>`;
        });
        tableHtml += `</tr></thead><tbody>`;

        variables.forEach((rowVar, rowIndex) => {
            tableHtml += `<tr>`;
            tableHtml += `<td style="border: 1px solid #ddd; padding: 6px; background: #f1f1f1; font-weight: 600; font-size: 12px; text-align: left;">${rowVar}</td>`;

            variables.forEach((colVar, colIndex) => {
                if (rowIndex === colIndex) {
                    tableHtml += `<td style="border: 1px solid #ddd; background: #e9e9e9; color: #aaa; font-size: 11px;">Main</td>`;
                } 
                else if (rowIndex > colIndex) {
                    tableHtml += `<td style="border: 1px solid #ddd; background: #fdfdfd;"></td>`;
                } 
                else {
                    const isActive = currentTerms.some(term => 
                        term.includes(rowVar) && term.includes(colVar) && term.length === 2
                    );
                    const bgStyle = isActive ? 'background-color: #4CAF50; color: white;' : 'background-color: #f5f5f5; color: #333;';
                    
                    tableHtml += `
                        <td style="border: 1px solid #ddd; padding: 4px;">
                            <button type="button" class="matrix-toggle-btn" data-row="${rowVar}" data-col="${colVar}" style="width: 100%; border: 1px solid #bbb; padding: 6px 4px; border-radius: 4px; cursor: pointer; font-size: 11px; font-weight: bold; transition: all 0.15s; ${bgStyle}">
                                ${isActive ? '✓ Active' : 'Add'}
                            </button>
                        </td>
                    `;
                }
            });
            tableHtml += `</tr>`;
        });
        tableHtml += `</tbody></table>`;

        // Section B: 3-Way Generator Build
        const activeTwoWayTerms = currentTerms.filter(term => term.length === 2);
        if (activeTwoWayTerms.length > 0 && variables.length > 2) {
            tableHtml += `
                <hr style="border: 0; border-top: 1px dashed #ccc; margin: 15px 0;">
                <p style="margin: 0 0 10px 0; font-weight: bold; color: #333;">3-Way Interaction Builder</p>
                <div style="display: flex; flex-direction: column; gap: 6px;">
            `;

            activeTwoWayTerms.forEach(twoWayTerm => {
                const v1 = twoWayTerm[0];
                const v2 = twoWayTerm[1];
                const remainingVars = variables.filter(v => v !== v1 && v !== v2);

                if (remainingVars.length > 0) {
                    tableHtml += `
                        <div style="display: flex; align-items: center; background: white; padding: 6px 10px; border: 1px solid #ddd; border-radius: 4px; gap: 12px;">
                            <span style="font-size: 11px; font-weight: bold; color: #555; min-width: 140px; background: #eef4f8; padding: 4px; border-radius: 3px;">
                                [2-Way] ${v1} × ${v2}
                            </span>
                            <div style="display: flex; gap: 6px; flex-wrap: wrap; align-items: center;">
                                <span style="font-size: 11px; color: #888;">Cross with:</span>
                    `;

                    remainingVars.forEach(v3 => {
                        const is3WayActive = currentTerms.some(t => 
                            t.includes(v1) && t.includes(v2) && t.includes(v3) && t.length === 3
                        );
                        const btnBg = is3WayActive ? 'background-color: #007bff; color: white; border-color: #0069d9;' : 'background-color: #f8f9fa; color: #333;';

                        tableHtml += `
                            <button type="button" class="threeway-toggle-btn" data-v1="${v1}" data-v2="${v2}" data-v3="${v3}" style="border: 1px solid #ccc; padding: 4px 8px; border-radius: 4px; cursor: pointer; font-size: 11px; font-weight: 600; transition: all 0.1s; ${btnBg}">
                                ${is3WayActive ? `✓ ${v3}` : `+ ${v3}`}
                            </button>
                        `;
                    });
                    tableHtml += `</div></div>`;
                }
            });
            tableHtml += `</div>`;
        }

        tableHtml += `</div>`;
        $container.html(tableHtml);

        $container.find('.matrix-toggle-btn').on('click', (event) => {
            const btn = event.currentTarget;
            module.exports.toggleInteraction(ui, btn.getAttribute('data-row'), btn.getAttribute('data-col'));
        });

        $container.find('.threeway-toggle-btn').on('click', (event) => {
            const btn = event.currentTarget;
            module.exports.toggleThreeWay(ui, btn.getAttribute('data-v1'), btn.getAttribute('data-v2'), btn.getAttribute('data-v3'));
        });
    },

    toggleInteraction: function(ui, var1, var2) {
        let terms = ui.modelTerms.getValue() || [];
        const index = terms.findIndex(term => 
            term.includes(var1) && term.includes(var2) && term.length === 2
        );
        let newTerms = terms.map(t => [...t]);

        if (index > -1) {
            newTerms = newTerms.filter(t => !(t.includes(var1) && t.includes(var2) && t.length === 3));
            const baseIndex = newTerms.findIndex(term => term.includes(var1) && term.includes(var2) && term.length === 2);
            newTerms.splice(baseIndex, 1);
        } else {
            newTerms.push([var1, var2]);
        }
        ui.modelTerms.setValue(newTerms);
        module.exports.renderMatrix(ui); 
    },

    toggleThreeWay: function(ui, v1, v2, v3) {
        let terms = ui.modelTerms.getValue() || [];
        const index = terms.findIndex(t => 
            t.includes(v1) && t.includes(v2) && t.includes(v3) && t.length === 3
        );
        let newTerms = terms.map(t => [...t]);

        if (index > -1) {
            newTerms.splice(index, 1);
        } else {
            newTerms.push([v1, v2, v3]);
        }
        ui.modelTerms.setValue(newTerms);
        module.exports.renderMatrix(ui);
    },

    // =========================================================================
    // 7. REGRESSION PANEL ENGINE B: UNIFORM PREDICTIONS PANEL
    // =========================================================================
    renderPredictionPanel: function(ui, context) {
        let $container = ui.predictionControl.$el;
        const variables = ui.factors.getValue() || [];

        if (!ui.predictionSpecs) {
            $container.html(`<div style="padding: 15px; border: 1px solid #ffcccc; color: #990000; border-radius: 4px; text-align: center; font-weight: bold;">Error: 'predictionSpecs' option is missing from your .a.yaml!</div>`);
            return;
        }

        if (variables.length === 0) {
            $container.html(`<div style="padding: 15px; border: 1px solid #ccc; background: #fafafa; border-radius: 4px; color: #666; font-style: italic; text-align: center;">Add variables to the 'Independent Variables(s)' box to configure prediction values.</div>`);
            return;
        }

        if (!context || typeof context.requestData !== 'function') {
            return;
        }

        // Step 1: Request 'columns' to distinguish categorical vs. continuous variables
        context.requestData('columns', { columns: variables, properties: ['name', 'measureType'] })
            .then(data => {
                const colMap = {};
                if (Array.isArray(data.columns)) {
                    data.columns.forEach(c => {
                        if (c && c.name) colMap[c.name] = c;
                    });
                } else if (data.columns && typeof data.columns === 'object') {
                    Object.assign(colMap, data.columns);
                }

                const catVariables = variables.filter(v => {
                    const col = colMap[v];
                    if (!col) return false;
                    const mType = String(col.measureType || '').toLowerCase();
                    return mType === 'nominal' || mType === 'ordinal';
                });

                // Step 2: Query 'column' (singular) for categorical variables to get their levels
                const levelPromises = catVariables.map(v =>
                    context.requestData('column', { columnName: v, properties: ['levels'] })
                        .then(colData => ({ name: v, levels: (colData && colData.levels) || [] }))
                        .catch(() => ({ name: v, levels: [] }))
                );

                Promise.all(levelPromises).then(results => {
                    const levelsMap = {};
                    results.forEach(({ name, levels: rawLevels }) => {
                        levelsMap[name] = rawLevels.map(lvl => {
                            if (typeof lvl === 'object' && lvl !== null) {
                                return lvl.label !== undefined ? lvl.label : lvl.value;
                            }
                            return lvl;
                        });
                    });

                    let currentSpecs = {};
                    try {
                        const rawSpecs = ui.predictionSpecs.getValue();
                        if (rawSpecs) currentSpecs = JSON.parse(rawSpecs);
                    } catch(e) {
                        currentSpecs = {};
                    }

                    let html = `
                        <div style="width: 100%; box-sizing: border-box; padding: 10px; border: 1px solid #dcdcdc; background-color: #f9f9f9; border-radius: 6px; font-family: sans-serif;">
                            <div style="display: flex; flex-direction: column; gap: 8px; width: 100%;">
                    `;

                    variables.forEach(v => {
                        const isCategorical = Object.prototype.hasOwnProperty.call(levelsMap, v);

                        if (isCategorical) {
                            const levels = levelsMap[v];
                            let selectedArr = [];
                            if (Array.isArray(currentSpecs[v])) {
                                selectedArr = currentSpecs[v].map(String);
                            } else if (currentSpecs[v] !== undefined && currentSpecs[v] !== "") {
                                selectedArr = [String(currentSpecs[v])];
                            }

                            let pillsHtml = levels.map(lvl => {
                                const isSelected = selectedArr.includes(String(lvl));
                                const pillStyle = isSelected
                                    ? 'background-color: #007bff; color: white; border-color: #0069d9;'
                                    : 'background-color: #f8f9fa; color: #333; border-color: #ccc;';

                                return `
                                    <button type="button" 
                                            class="predict-level-pill" 
                                            data-var="${v}" 
                                            data-level="${lvl}" 
                                            style="border: 1px solid; padding: 3px 7px; border-radius: 4px; cursor: pointer; font-size: 11px; font-weight: 600; transition: all 0.1s; ${pillStyle}">
                                        ${isSelected ? `✓ ${lvl}` : lvl}
                                    </button>
                                `;
                            }).join('');

                            const statusHint = selectedArr.length === 0
                                ? `<span style="font-size: 11px; color: #888; font-style: italic;">(Auto: Mode)</span>`
                                : ``;

                            html += `
                                <div class="prediction-row" style="display: flex; align-items: flex-start; background: white; padding: 6px 8px; border: 1px solid #ddd; border-radius: 4px; gap: 8px; width: 100%; box-sizing: border-box;">
                                    <span style="font-size: 12px; font-weight: bold; color: #444; width: 85px; flex-shrink: 0; padding-top: 3px; white-space: nowrap; overflow: hidden; text-overflow: ellipsis;" title="${v}">${v}</span>
                                    <div style="display: flex; flex: 1; min-width: 0; flex-wrap: wrap; align-items: center; gap: 5px;">
                                        ${pillsHtml}
                                        ${statusHint}
                                    </div>
                                </div>
                            `;
                        } else {
                            let displayVal = (currentSpecs[v] !== undefined && !Array.isArray(currentSpecs[v])) ? currentSpecs[v] : "";
                            html += `
                                <div class="prediction-row" style="display: flex; align-items: center; background: white; padding: 6px 8px; border: 1px solid #ddd; border-radius: 4px; gap: 8px; width: 100%; box-sizing: border-box;">
                                    <span style="font-size: 12px; font-weight: bold; color: #444; width: 85px; flex-shrink: 0; white-space: nowrap; overflow: hidden; text-overflow: ellipsis;" title="${v}">${v}</span>
                                    <div style="display: flex; flex: 1; min-width: 0; align-items: center;">
                                        <input type="text" 
                                               class="predict-input basic-text-box" 
                                               data-var="${v}" 
                                               value="${displayVal}" 
                                               placeholder="(Auto: Mean)" 
                                               style="width: 100%; box-sizing: border-box; padding: 4px 8px; border: 1px solid #ccc; border-radius: 4px; font-size: 12px; height: 24px; background: white; color: #333;">
                                    </div>
                                </div>
                            `;
                        }
                    });

                    html += `</div></div>`;
                    $container.html(html);
                    module.exports.fitCardToPanel($container);

                    // --- REALTIME EVENT MONITORS ---
                    $container.find('.predict-input').on('input change', function() {
                        const varName = this.getAttribute('data-var');
                        const targetVal = this.value.trim();
                        module.exports.updateSpecValue(ui, varName, targetVal);
                    });

                    $container.find('.predict-level-pill').on('click', function() {
                        const varName = this.getAttribute('data-var');
                        const levelVal = this.getAttribute('data-level');
                        module.exports.togglePredictLevel(ui, context, varName, levelVal);
                    });
                });
            });
    },

    togglePredictLevel: function(ui, context, varName, levelVal) {
        if (!ui.predictionSpecs) return;
        let currentSpecs = {};
        try {
            const rawSpecs = ui.predictionSpecs.getValue();
            if (rawSpecs) currentSpecs = JSON.parse(rawSpecs);
        } catch(e) { currentSpecs = {}; }

        let currentList = [];
        if (Array.isArray(currentSpecs[varName])) {
            currentList = currentSpecs[varName].map(String);
        } else if (currentSpecs[varName] !== undefined && currentSpecs[varName] !== "") {
            currentList = [String(currentSpecs[varName])];
        }

        const idx = currentList.indexOf(String(levelVal));
        if (idx > -1) {
            currentList.splice(idx, 1);
        } else {
            currentList.push(String(levelVal));
        }

        if (currentList.length === 0) {
            delete currentSpecs[varName];
        } else {
            currentSpecs[varName] = currentList;
        }

        const activeVars = ui.factors.getValue() || [];
        Object.keys(currentSpecs).forEach(k => {
            if (!activeVars.includes(k)) delete currentSpecs[k];
        });

        ui.predictionSpecs.setValue(JSON.stringify(currentSpecs));
        module.exports.renderPredictionPanel(ui, context);
    },

    updateSpecValue: function(ui, varName, value) {
        if (!ui.predictionSpecs) return;
        let currentSpecs = {};
        try {
            const rawSpecs = ui.predictionSpecs.getValue();
            if (rawSpecs) currentSpecs = JSON.parse(rawSpecs);
        } catch(e) { currentSpecs = {}; }

        if (value === "") { 
            delete currentSpecs[varName]; 
        } else { 
            currentSpecs[varName] = value; 
        }

        const activeVars = ui.factors.getValue() || [];
        Object.keys(currentSpecs).forEach(k => {
            if (!activeVars.includes(k)) delete currentSpecs[k];
        });

        ui.predictionSpecs.setValue(JSON.stringify(currentSpecs));
    },
    

    // =========================================================================
    // 7B. COX PH TIME-TO-EVENT PREDICTIONS PANEL
    // =========================================================================
    renderCoxPredictionPanel: function(ui, context) {
        let $container = ui.coxPredictionControl.$el;
        const variables = ui.factors.getValue() || [];

        if (!ui.predictionSpecs) {
            $container.html(`<div style="padding: 15px; border: 1px solid #ffcccc; color: #990000; border-radius: 4px; text-align: center; font-weight: bold;">Error: 'predictionSpecs' option is missing from your .a.yaml!</div>`);
            return;
        }

        const escapeAttr = (val) => String(val ?? '').replace(/&/g, '&amp;').replace(/"/g, '&quot;');

        const buildTimeRowHtml = (currentSpecs) => {
            const rawTime = (currentSpecs.time !== undefined && !Array.isArray(currentSpecs.time))
                ? currentSpecs.time
                : (Array.isArray(currentSpecs.time) ? currentSpecs.time.join(', ') : "");

            return `
                <div class="prediction-row prediction-time-row" style="display: flex; align-items: center; background: #f0f6ff; padding: 6px 8px; border: 1px solid #b8d4f5; border-radius: 4px; gap: 8px; width: 100%; box-sizing: border-box;">
                    <span style="font-size: 12px; font-weight: bold; color: #004085; width: 85px; flex-shrink: 0; white-space: nowrap; overflow: hidden; text-overflow: ellipsis;" title="Time">Time</span>
                    <div style="display: flex; flex: 1; min-width: 0; align-items: center;">
                        <input type="text" 
                               class="predict-input basic-text-box" 
                               data-var="time" 
                               value="${escapeAttr(rawTime)}" 
                               placeholder="(Auto: Median)" 
                               style="width: 100%; box-sizing: border-box; padding: 4px 8px; border: 1px solid #9ec5fe; border-radius: 4px; font-size: 12px; height: 24px; background: white; color: #333;">
                    </div>
                </div>
            `;
        };

        const bindPanelEvents = () => {
            $container.find('.predict-input').on('input change', function() {
                const varName = this.getAttribute('data-var');
                const targetVal = this.value.trim();
                module.exports.updateCoxSpecValue(ui, varName, targetVal);
            });

            $container.find('.predict-level-pill').on('click', function() {
                const varName = this.getAttribute('data-var');
                const levelVal = this.getAttribute('data-level');
                module.exports.toggleCoxPredictLevel(ui, context, varName, levelVal);
            });
        };

        let currentSpecs = {};
        try {
            const rawSpecs = ui.predictionSpecs.getValue();
            if (rawSpecs) currentSpecs = JSON.parse(rawSpecs);
        } catch(e) {
            currentSpecs = {};
        }

        if (variables.length === 0) {
            let emptyHtml = `
                <div style="width: 100%; box-sizing: border-box; padding: 10px; border: 1px solid #dcdcdc; background-color: #f9f9f9; border-radius: 6px; font-family: sans-serif;">
                    <div style="display: flex; flex-direction: column; gap: 8px; width: 100%;">
                        ${buildTimeRowHtml(currentSpecs)}
                        <div style="padding: 10px; border: 1px dashed #ccc; background: #fafafa; border-radius: 4px; color: #666; font-style: italic; text-align: center; font-size: 12px;">
                            Add variables to the 'Independent Variables(s)' box to configure covariate prediction values.
                        </div>
                    </div>
                </div>
            `;
            $container.html(emptyHtml);
            module.exports.fitCardToPanel($container);
            bindPanelEvents();
            return;
        }

        if (!context || typeof context.requestData !== 'function') {
            return;
        }

        context.requestData('columns', { columns: variables, properties: ['name', 'measureType'] })
            .then(data => {
                const colMap = {};
                if (Array.isArray(data.columns)) {
                    data.columns.forEach(c => {
                        if (c && c.name) colMap[c.name] = c;
                    });
                } else if (data.columns && typeof data.columns === 'object') {
                    Object.assign(colMap, data.columns);
                }

                const catVariables = variables.filter(v => {
                    const col = colMap[v];
                    if (!col) return false;
                    const mType = String(col.measureType || '').toLowerCase();
                    return mType === 'nominal' || mType === 'ordinal';
                });

                const levelPromises = catVariables.map(v =>
                    context.requestData('column', { columnName: v, properties: ['levels'] })
                        .then(colData => ({ name: v, levels: (colData && colData.levels) || [] }))
                        .catch(() => ({ name: v, levels: [] }))
                );

                Promise.all(levelPromises).then(results => {
                    const levelsMap = {};
                    results.forEach(({ name, levels: rawLevels }) => {
                        levelsMap[name] = rawLevels.map(lvl => {
                            if (typeof lvl === 'object' && lvl !== null) {
                                return lvl.label !== undefined ? lvl.label : lvl.value;
                            }
                            return lvl;
                        });
                    });

                    let latestSpecs = {};
                    try {
                        const rawSpecs = ui.predictionSpecs.getValue();
                        if (rawSpecs) latestSpecs = JSON.parse(rawSpecs);
                    } catch(e) {
                        latestSpecs = {};
                    }

                    let html = `
                        <div style="width: 100%; box-sizing: border-box; padding: 10px; border: 1px solid #dcdcdc; background-color: #f9f9f9; border-radius: 6px; font-family: sans-serif;">
                            <div style="display: flex; flex-direction: column; gap: 8px; width: 100%;">
                                ${buildTimeRowHtml(latestSpecs)}
                    `;

                    variables.forEach(v => {
                        const isCategorical = Object.prototype.hasOwnProperty.call(levelsMap, v);

                        if (isCategorical) {
                            const levels = levelsMap[v];
                            let selectedArr = [];
                            if (Array.isArray(latestSpecs[v])) {
                                selectedArr = latestSpecs[v].map(String);
                            } else if (latestSpecs[v] !== undefined && latestSpecs[v] !== "") {
                                selectedArr = [String(latestSpecs[v])];
                            }

                            let pillsHtml = levels.map(lvl => {
                                const isSelected = selectedArr.includes(String(lvl));
                                const pillStyle = isSelected
                                    ? 'background-color: #007bff; color: white; border-color: #0069d9;'
                                    : 'background-color: #f8f9fa; color: #333; border-color: #ccc;';

                                return `
                                    <button type="button" 
                                            class="predict-level-pill" 
                                            data-var="${escapeAttr(v)}" 
                                            data-level="${escapeAttr(lvl)}" 
                                            style="border: 1px solid; padding: 3px 7px; border-radius: 4px; cursor: pointer; font-size: 11px; font-weight: 600; transition: all 0.1s; ${pillStyle}">
                                        ${isSelected ? `✓ ${lvl}` : lvl}
                                    </button>
                                `;
                            }).join('');

                            const statusHint = selectedArr.length === 0
                                ? `<span style="font-size: 11px; color: #888; font-style: italic;">(Auto: Mode)</span>`
                                : ``;

                            html += `
                                <div class="prediction-row" style="display: flex; align-items: flex-start; background: white; padding: 6px 8px; border: 1px solid #ddd; border-radius: 4px; gap: 8px; width: 100%; box-sizing: border-box;">
                                    <span style="font-size: 12px; font-weight: bold; color: #444; width: 85px; flex-shrink: 0; padding-top: 3px; white-space: nowrap; overflow: hidden; text-overflow: ellipsis;" title="${escapeAttr(v)}">${v}</span>
                                    <div style="display: flex; flex: 1; min-width: 0; flex-wrap: wrap; align-items: center; gap: 5px;">
                                        ${pillsHtml}
                                        ${statusHint}
                                    </div>
                                </div>
                            `;
                        } else {
                            let displayVal = (latestSpecs[v] !== undefined && !Array.isArray(latestSpecs[v])) ? latestSpecs[v] : "";
                            html += `
                                <div class="prediction-row" style="display: flex; align-items: center; background: white; padding: 6px 8px; border: 1px solid #ddd; border-radius: 4px; gap: 8px; width: 100%; box-sizing: border-box;">
                                    <span style="font-size: 12px; font-weight: bold; color: #444; width: 85px; flex-shrink: 0; white-space: nowrap; overflow: hidden; text-overflow: ellipsis;" title="${escapeAttr(v)}">${v}</span>
                                    <div style="display: flex; flex: 1; min-width: 0; align-items: center;">
                                        <input type="text" 
                                               class="predict-input basic-text-box" 
                                               data-var="${escapeAttr(v)}" 
                                               value="${escapeAttr(displayVal)}" 
                                               placeholder="(Auto: Mean)" 
                                               style="width: 100%; box-sizing: border-box; padding: 4px 8px; border: 1px solid #ccc; border-radius: 4px; font-size: 12px; height: 24px; background: white; color: #333;">
                                    </div>
                                </div>
                            `;
                        }
                    });

                    html += `</div></div>`;
                    $container.html(html);
                    module.exports.fitCardToPanel($container);
                    bindPanelEvents();
                });
            });
    },

    toggleCoxPredictLevel: function(ui, context, varName, levelVal) {
        if (!ui.predictionSpecs) return;
        let currentSpecs = {};
        try {
            const rawSpecs = ui.predictionSpecs.getValue();
            if (rawSpecs) currentSpecs = JSON.parse(rawSpecs);
        } catch(e) { currentSpecs = {}; }

        let currentList = [];
        if (Array.isArray(currentSpecs[varName])) {
            currentList = currentSpecs[varName].map(String);
        } else if (currentSpecs[varName] !== undefined && currentSpecs[varName] !== "") {
            currentList = [String(currentSpecs[varName])];
        }

        const idx = currentList.indexOf(String(levelVal));
        if (idx > -1) {
            currentList.splice(idx, 1);
        } else {
            currentList.push(String(levelVal));
        }

        if (currentList.length === 0) {
            delete currentSpecs[varName];
        } else {
            currentSpecs[varName] = currentList;
        }

        const activeVars = ui.factors.getValue() || [];
        Object.keys(currentSpecs).forEach(k => {
            if (k !== 'time' && !activeVars.includes(k)) delete currentSpecs[k];
        });

        ui.predictionSpecs.setValue(JSON.stringify(currentSpecs));
        module.exports.renderCoxPredictionPanel(ui, context);
    },

    updateCoxSpecValue: function(ui, varName, value) {
        if (!ui.predictionSpecs) return;
        let currentSpecs = {};
        try {
            const rawSpecs = ui.predictionSpecs.getValue();
            if (rawSpecs) currentSpecs = JSON.parse(rawSpecs);
        } catch(e) { currentSpecs = {}; }

        if (value === "") { 
            delete currentSpecs[varName]; 
        } else { 
            currentSpecs[varName] = value; 
        }

        const activeVars = ui.factors.getValue() || [];
        Object.keys(currentSpecs).forEach(k => {
            if (k !== 'time' && !activeVars.includes(k)) delete currentSpecs[k];
        });

        ui.predictionSpecs.setValue(JSON.stringify(currentSpecs));
    },
    
    
    // =========================================================================
    // 8. REGRESSION PANEL ENGINE C: REFERENCE LEVELS PANEL
    // =========================================================================
    renderRefLevelsPanel: function(ui, context) {
        let $container = ui.refLevelsControl.$el;
        const variables = ui.factors.getValue() || [];

        if (!ui.refSpecs) {
            $container.html(`<div style="padding: 15px; border: 1px solid #ffcccc; color: #990000; border-radius: 4px; text-align: center; font-weight: bold;">Error: 'refSpecs' option is missing from your .a.yaml!</div>`);
            return;
        }

        if (variables.length === 0) {
            $container.html(`<div style="padding: 15px; border: 1px solid #ccc; background: #fafafa; border-radius: 4px; color: #666; font-style: italic; text-align: center;">Add categorical variables to 'Independent Variables(s)' to set reference levels.</div>`);
            return;
        }

        if (!context || typeof context.requestData !== 'function') {
            return;
        }

        // Step 1: Request 'columns' to identify nominal/ordinal variables
        context.requestData('columns', { columns: variables, properties: ['name', 'measureType'] })
            .then(data => {
                const colMap = {};
                if (Array.isArray(data.columns)) {
                    data.columns.forEach(c => {
                        if (c && c.name) colMap[c.name] = c;
                    });
                } else if (data.columns && typeof data.columns === 'object') {
                    Object.assign(colMap, data.columns);
                }

                const catVariables = variables.filter(v => {
                    const col = colMap[v];
                    if (!col) return false;
                    const mType = String(col.measureType || '').toLowerCase();
                    return mType === 'nominal' || mType === 'ordinal';
                });

                if (catVariables.length === 0) {
                    $container.html(`<div style="padding: 15px; border: 1px solid #ccc; background: #fafafa; border-radius: 4px; color: #666; font-style: italic; text-align: center;">Add categorical variables to 'Independent Variables(s)' to set reference levels.</div>`);
                    return;
                }

                // Step 2: Query 'column' (singular) for each categorical variable to retrieve its 'levels'
                const levelPromises = catVariables.map(v =>
                    context.requestData('column', { columnName: v, properties: ['levels'] })
                        .then(colData => ({ name: v, levels: (colData && colData.levels) || [] }))
                        .catch(() => ({ name: v, levels: [] }))
                );

                Promise.all(levelPromises).then(results => {
                    let currentRefs = {};
                    try {
                        const rawRefs = ui.refSpecs.getValue();
                        if (rawRefs) currentRefs = JSON.parse(rawRefs);
                    } catch(e) {
                        currentRefs = {};
                    }

                    let specsUpdated = false;
                    let html = `
                        <div style="width: 100%; box-sizing: border-box; padding: 12px; border: 1px solid #dcdcdc; background-color: #f9f9f9; border-radius: 6px; font-family: sans-serif;">
                            <div style="display: flex; flex-direction: column; gap: 8px;">
                    `;

                    results.forEach(({ name: v, levels: rawLevels }) => {
                        const levels = rawLevels.map(lvl => {
                            if (typeof lvl === 'object' && lvl !== null) {
                                return lvl.label !== undefined ? lvl.label : lvl.value;
                            }
                            return lvl;
                        });

                        let selectedRef = currentRefs[v];
                        if (selectedRef === undefined || !levels.map(String).includes(String(selectedRef))) {
                            selectedRef = levels.length > 0 ? levels[0] : "";
                            if (selectedRef !== "") {
                                currentRefs[v] = selectedRef;
                                specsUpdated = true;
                            }
                        }

                        let optionsHtml = levels.map(lvl => {
                            const isSelected = (String(lvl) === String(selectedRef)) ? 'selected' : '';
                            return `<option value="${lvl}" ${isSelected}>${lvl}</option>`;
                        }).join('');

                        html += `
                            <div class="reflevel-row" style="display: flex; align-items: center; justify-content: space-between; background: white; padding: 6px 10px; border: 1px solid #ddd; border-radius: 4px; gap: 10px;">
                                <span style="font-size: 12px; font-weight: bold; color: #444; min-width: 110px; white-space: nowrap; overflow: hidden; text-overflow: ellipsis;" title="${v}">${v}</span>
                                <select class="ref-select" data-var="${v}" style="flex-grow: 1; padding: 4px 8px; border: 1px solid #ccc; border-radius: 4px; font-size: 12px; background: white; color: #333;">
                                    ${optionsHtml}
                                </select>
                            </div>
                        `;
                    });

                    html += `</div></div>`;
                    $container.html(html);
                    module.exports.fitCardToPanel($container);

                    if (specsUpdated) {
                        Object.keys(currentRefs).forEach(k => {
                            if (!catVariables.includes(k)) delete currentRefs[k];
                        });
                        ui.refSpecs.setValue(JSON.stringify(currentRefs));
                    }

                    // --- REALTIME EVENT MONITOR ---
                    $container.find('.ref-select').on('change', function() {
                        const varName = this.getAttribute('data-var');
                        const targetVal = this.value;
                        module.exports.updateRefValue(ui, varName, targetVal);
                    });
                });
            });
    },

    updateRefValue: function(ui, varName, value) {
        if (!ui.refSpecs) return;
        let currentRefs = {};
        try {
            const rawRefs = ui.refSpecs.getValue();
            if (rawRefs) currentRefs = JSON.parse(rawRefs);
        } catch(e) { currentRefs = {}; }

        currentRefs[varName] = value;

        const activeVars = ui.factors.getValue() || [];
        Object.keys(currentRefs).forEach(k => {
            if (!activeVars.includes(k)) delete currentRefs[k];
        });

        ui.refSpecs.setValue(JSON.stringify(currentRefs));
    },
    
    // =========================================================================
    // 9. REGRESSION PANEL ENGINE D: VISUALIZATION BUILDER
    // =========================================================================
    renderPlotPanel: function(ui, context) {
        let $container = ui.plotControl.$el;
        const variables = ui.factors.getValue() || [];

        if (!ui.plotSpecs) {
            $container.html(`<div style="padding: 15px; border: 1px solid #ffcccc; color: #990000; border-radius: 4px; text-align: center; font-weight: bold;">Error: 'plotSpecs' option is missing from your .a.yaml!</div>`);
            return;
        }

        if (variables.length === 0) {
            if (ui.hasPredPlot) ui.hasPredPlot.setValue(false);
            $container.html(`<div style="padding: 15px; border: 1px solid #ccc; background: #fafafa; border-radius: 4px; color: #666; font-style: italic; text-align: center;">Add variables to the 'Independent Variables(s)' box to configure plots.</div>`);
            return;
        }

        if (!context || typeof context.requestData !== 'function') {
            return;
        }

        context.requestData('columns', { columns: variables, properties: ['name', 'measureType'] })
            .then(data => {
                const colMap = {};
                if (Array.isArray(data.columns)) {
                    data.columns.forEach(c => {
                        if (c && c.name) colMap[c.name] = c;
                    });
                } else if (data.columns && typeof data.columns === 'object') {
                    Object.assign(colMap, data.columns);
                }

                const contVariables = variables.filter(v => {
                    const col = colMap[v];
                    return col && String(col.measureType || '').toLowerCase() === 'continuous';
                });

                if (contVariables.length === 0) {
                    if (ui.hasPredPlot) ui.hasPredPlot.setValue(false);
                    $container.html(`<div style="padding: 15px; border: 1px solid #ccc; background: #fafafa; border-radius: 4px; color: #666; font-style: italic; text-align: center;">Add at least one continuous variable to 'Independent Variables(s)' to plot predictions.</div>`);
                    return;
                }

                // Read & prune existing plotSpecs against active variables
                let specs = { xVar: "", xRange: "", splitVars: {} };
                try {
                    const raw = ui.plotSpecs.getValue();
                    if (raw) {
                        const parsed = JSON.parse(raw);
                        if (parsed && typeof parsed === 'object') {
                            specs.xVar = parsed.xVar || "";
                            specs.xRange = parsed.xRange || "";
                            specs.splitVars = (parsed.splitVars && typeof parsed.splitVars === 'object') ? parsed.splitVars : {};
                        }
                    }
                } catch(e) {}

                let needsSync = false;
                // Default to the first continuous variable if none is set or previous was removed
                if (!specs.xVar || !contVariables.includes(specs.xVar)) {
                    specs.xVar = contVariables[0];
                    specs.xRange = "";
                    needsSync = true;
                }
                Object.keys(specs.splitVars).forEach(k => {
                    if (!variables.includes(k) || k === specs.xVar) {
                        delete specs.splitVars[k];
                        needsSync = true;
                    }
                });

                if (needsSync) {
                    ui.plotSpecs.setValue(JSON.stringify(specs));
                }
                if (ui.hasPredPlot) {
                    ui.hasPredPlot.setValue(true);
                }

                // --- SECTION A: PRIMARY X-AXIS CONTINUOUS VARIABLE ---
                let xOptionsHtml = contVariables.map(v => {
                    const isSel = (v === specs.xVar) ? 'selected' : '';
                    return `<option value="${v}" ${isSel}>${v}</option>`;
                }).join('');

                let html = `
                    <div style="width: 100%; box-sizing: border-box; padding: 10px; border: 1px solid #dcdcdc; background-color: #f9f9f9; border-radius: 6px; font-family: sans-serif;">
                        <div style="display: flex; flex-direction: column; gap: 8px; background: white; padding: 8px 10px; border: 1px solid #ddd; border-radius: 4px; width: 100%; box-sizing: border-box;">
                            <div style="display: flex; align-items: center; justify-content: space-between; gap: 8px; width: 100%;">
                                <span style="font-size: 12px; font-weight: bold; color: #444; width: 95px; flex-shrink: 0;">X-Axis Variable</span>
                                <select class="plot-x-select" style="flex: 1; min-width: 0; padding: 4px 8px; border: 1px solid #ccc; border-radius: 4px; font-size: 12px; background: white; color: #333;">
                                    ${xOptionsHtml}
                                </select>
                            </div>
                `;

                // --- SECTION B: CONDITIONING / SPLITTING VARIABLES ---
                if (specs.xVar !== "") {
                    const splitCandidates = variables.filter(v => v !== specs.xVar);

                    if (splitCandidates.length > 0) {
                        html += `
                            <hr style="border: 0; border-top: 1px dashed #ddd; margin: 4px 0;">
                            <div style="display: flex; flex-direction: column; gap: 6px;">
                                <span style="font-size: 11px; font-weight: bold; color: #555;">Split / Group By (Optional):</span>
                                <div style="display: flex; flex-wrap: wrap; gap: 6px;">
                        `;

                        splitCandidates.forEach(v => {
                            const isActive = Object.prototype.hasOwnProperty.call(specs.splitVars, v);
                            const col = colMap[v];
                            const isCat = col && ['nominal', 'ordinal'].includes(String(col.measureType || '').toLowerCase());
                            const badge = isCat ? 'Levels' : 'Quantiles';

                            const btnStyle = isActive
                                ? 'background-color: #007bff; color: white; border-color: #0069d9;'
                                : 'background-color: #f8f9fa; color: #333; border-color: #ccc;';

                            html += `
                                <button type="button"
                                        class="plot-split-pill"
                                        data-var="${v}"
                                        style="border: 1px solid; padding: 4px 8px; border-radius: 4px; cursor: pointer; font-size: 11px; font-weight: 600; transition: all 0.1s; ${btnStyle}">
                                    ${isActive ? `✓ ${v}` : `+ ${v}`} <span style="opacity: 0.75; font-weight: normal;">(${badge})</span>
                                </button>
                            `;
                        });

                        html += `</div>`;

                        // Custom value overrides for active continuous split variables
                        const activeSplitKeys = Object.keys(specs.splitVars);
                        activeSplitKeys.forEach(sv => {
                            const col = colMap[sv];
                            const isCat = col && ['nominal', 'ordinal'].includes(String(col.measureType || '').toLowerCase());

                            if (isCat) {
                                html += `
                                    <div style="display: flex; align-items: center; justify-content: space-between; background: #f4f8fb; padding: 5px 8px; border: 1px solid #d0e2f2; border-radius: 4px; gap: 8px;">
                                        <span style="font-size: 11px; font-weight: bold; color: #333; min-width: 100px;">${sv}</span>
                                        <span style="font-size: 11px; color: #555; font-style: italic;">Split across all factor levels</span>
                                    </div>
                                `;
                            } else {
                                const customVal = specs.splitVars[sv] || "";
                                html += `
                                    <div style="display: flex; align-items: center; justify-content: space-between; background: #f4f8fb; padding: 5px 8px; border: 1px solid #d0e2f2; border-radius: 4px; gap: 8px; width: 100%; box-sizing: border-box;">
                                        <span style="font-size: 11px; font-weight: bold; color: #333; width: 75px; flex-shrink: 0; white-space: nowrap; overflow: hidden; text-overflow: ellipsis;" title="${sv}">${sv}</span>
                                        <input type="text"
                                               class="plot-split-input basic-text-box"
                                               data-var="${sv}"
                                               value="${customVal}"
                                               placeholder="Auto: Q1, Q2, Q3 (or e.g. 1.5, 4, 5.5)"
                                               style="flex: 1; min-width: 0; width: 100%; box-sizing: border-box; padding: 3px 6px; border: 1px solid #ccc; border-radius: 4px; font-size: 11px; height: 22px; background: white; color: #333;">
                                    </div>
                                `;
                            }
                        });

                        html += `</div>`;
                    }
                }

                html += `</div></div>`;
                $container.html(html);
                module.exports.fitCardToPanel($container);

                // --- REALTIME EVENT MONITORS ---
                $container.find('.plot-x-select').on('change', function() {
                    module.exports.updatePlotXVar(ui, context, this.value);
                });

                $container.find('.plot-split-pill').on('click', function() {
                    const varName = this.getAttribute('data-var');
                    module.exports.togglePlotSplitVar(ui, context, varName);
                });

                $container.find('.plot-split-input').on('input change', function() {
                    const varName = this.getAttribute('data-var');
                    const val = this.value.trim();
                    module.exports.updatePlotSplitVal(ui, varName, val);
                });
            });
    },

    updatePlotXVar: function(ui, context, xVar) {
        if (!ui.plotSpecs) return;
        let specs = { xVar: "", xRange: "", splitVars: {} };
        try {
            const raw = ui.plotSpecs.getValue();
            if (raw) specs = Object.assign(specs, JSON.parse(raw));
        } catch(e) {}

        specs.xVar = xVar;
        if (xVar === "") {
            specs.splitVars = {};
        } else if (specs.splitVars && Object.prototype.hasOwnProperty.call(specs.splitVars, xVar)) {
            delete specs.splitVars[xVar];
        }

        ui.plotSpecs.setValue(JSON.stringify(specs));
        module.exports.renderPlotPanel(ui, context);
    },

    togglePlotSplitVar: function(ui, context, varName) {
        if (!ui.plotSpecs) return;
        let specs = { xVar: "", xRange: "", splitVars: {} };
        try {
            const raw = ui.plotSpecs.getValue();
            if (raw) specs = Object.assign(specs, JSON.parse(raw));
        } catch(e) {}

        if (!specs.splitVars) specs.splitVars = {};
        if (Object.prototype.hasOwnProperty.call(specs.splitVars, varName)) {
            delete specs.splitVars[varName];
        } else {
            specs.splitVars[varName] = "";
        }

        ui.plotSpecs.setValue(JSON.stringify(specs));
        module.exports.renderPlotPanel(ui, context);
    },

    updatePlotSplitVal: function(ui, varName, val) {
        if (!ui.plotSpecs) return;
        let specs = { xVar: "", xRange: "", splitVars: {} };
        try {
            const raw = ui.plotSpecs.getValue();
            if (raw) specs = Object.assign(specs, JSON.parse(raw));
        } catch(e) {}

        if (!specs.splitVars) specs.splitVars = {};
        specs.splitVars[varName] = val;

        ui.plotSpecs.setValue(JSON.stringify(specs));
    },



    // =========================================================================
    // 9B. COX PH VISUALIZATION BUILDER (Time on X-Axis, Split Variables Only)
    // =========================================================================
    renderCoxPlotPanel: function(ui, context) {
        let $container = ui.coxPlotControl.$el;
        const variables = ui.factors.getValue() || [];

        if (!ui.plotSpecs) {
            $container.html(`<div style="padding: 15px; border: 1px solid #ffcccc; color: #990000; border-radius: 4px; text-align: center; font-weight: bold;">Error: 'plotSpecs' option is missing from your .a.yaml!</div>`);
            return;
        }

        const escapeAttr = (val) => String(val ?? '').replace(/&/g, '&amp;').replace(/"/g, '&quot;');

        // Read & prune existing plotSpecs against active variables (no xVar needed)
        let specs = { xRange: "", splitVars: {} };
        try {
            const raw = ui.plotSpecs.getValue();
            if (raw) {
                const parsed = JSON.parse(raw);
                if (parsed && typeof parsed === 'object') {
                    specs.xRange = parsed.xRange || "";
                    specs.splitVars = (parsed.splitVars && typeof parsed.splitVars === 'object') ? parsed.splitVars : {};
                }
            }
        } catch(e) {}

        let needsSync = false;
        Object.keys(specs.splitVars).forEach(k => {
            if (!variables.includes(k)) {
                delete specs.splitVars[k];
                needsSync = true;
            }
        });

        if (needsSync) {
            ui.plotSpecs.setValue(JSON.stringify(specs));
        }
        if (ui.hasPredPlot) {
            ui.hasPredPlot.setValue(true);
        }

        if (variables.length === 0) {
            $container.html(`
                <div style="width: 100%; box-sizing: border-box; padding: 12px; border: 1px solid #ccc; background: #fafafa; border-radius: 4px; color: #666; font-style: italic; text-align: center; font-size: 12px;">
                    Plotting overall baseline survival curve over time.<br>Add variables to 'Independent Variable(s)' to split curves by group.
                </div>
            `);
            module.exports.fitCardToPanel($container);
            return;
        }

        if (!context || typeof context.requestData !== 'function') {
            return;
        }

        context.requestData('columns', { columns: variables, properties: ['name', 'measureType'] })
            .then(data => {
                const colMap = {};
                if (Array.isArray(data.columns)) {
                    data.columns.forEach(c => {
                        if (c && c.name) colMap[c.name] = c;
                    });
                } else if (data.columns && typeof data.columns === 'object') {
                    Object.assign(colMap, data.columns);
                }

                let html = `
                    <div style="width: 100%; box-sizing: border-box; padding: 10px; border: 1px solid #dcdcdc; background-color: #f9f9f9; border-radius: 6px; font-family: sans-serif;">
                        <div style="display: flex; flex-direction: column; gap: 8px; background: white; padding: 8px 10px; border: 1px solid #ddd; border-radius: 4px; width: 100%; box-sizing: border-box;">
                            <div style="display: flex; flex-direction: column; gap: 6px;">
                                <span style="font-size: 11px; font-weight: bold; color: #555;">Split / Group Survival Curves By (Optional):</span>
                                <div style="display: flex; flex-wrap: wrap; gap: 6px;">
                `;

                variables.forEach(v => {
                    const isActive = Object.prototype.hasOwnProperty.call(specs.splitVars, v);
                    const col = colMap[v];
                    const isCat = col && ['nominal', 'ordinal'].includes(String(col.measureType || '').toLowerCase());
                    const badge = isCat ? 'Levels' : 'Quantiles';

                    const btnStyle = isActive
                        ? 'background-color: #007bff; color: white; border-color: #0069d9;'
                        : 'background-color: #f8f9fa; color: #333; border-color: #ccc;';

                    html += `
                        <button type="button"
                                class="cox-plot-split-pill"
                                data-var="${escapeAttr(v)}"
                                style="border: 1px solid; padding: 4px 8px; border-radius: 4px; cursor: pointer; font-size: 11px; font-weight: 600; transition: all 0.1s; ${btnStyle}">
                            ${isActive ? `✓ ${v}` : `+ ${v}`} <span style="opacity: 0.75; font-weight: normal;">(${badge})</span>
                        </button>
                    `;
                });

                html += `</div>`;

                // Custom value overrides for active continuous split variables
                const activeSplitKeys = Object.keys(specs.splitVars);
                activeSplitKeys.forEach(sv => {
                    const col = colMap[sv];
                    const isCat = col && ['nominal', 'ordinal'].includes(String(col.measureType || '').toLowerCase());

                    if (isCat) {
                        html += `
                            <div style="display: flex; align-items: center; justify-content: space-between; background: #f4f8fb; padding: 5px 8px; border: 1px solid #d0e2f2; border-radius: 4px; gap: 8px;">
                                <span style="font-size: 11px; font-weight: bold; color: #333; min-width: 100px;">${sv}</span>
                                <span style="font-size: 11px; color: #555; font-style: italic;">Split across all factor levels</span>
                            </div>
                        `;
                    } else {
                        const customVal = specs.splitVars[sv] || "";
                        html += `
                            <div style="display: flex; align-items: center; justify-content: space-between; background: #f4f8fb; padding: 5px 8px; border: 1px solid #d0e2f2; border-radius: 4px; gap: 8px; width: 100%; box-sizing: border-box;">
                                <span style="font-size: 11px; font-weight: bold; color: #333; width: 75px; flex-shrink: 0; white-space: nowrap; overflow: hidden; text-overflow: ellipsis;" title="${escapeAttr(sv)}">${sv}</span>
                                <input type="text"
                                       class="cox-plot-split-input basic-text-box"
                                       data-var="${escapeAttr(sv)}"
                                       value="${escapeAttr(customVal)}"
                                       placeholder="Auto: Q1, Q2, Q3 (or e.g. 50, 70)"
                                       style="flex: 1; min-width: 0; width: 100%; box-sizing: border-box; padding: 3px 6px; border: 1px solid #ccc; border-radius: 4px; font-size: 11px; height: 22px; background: white; color: #333;">
                            </div>
                        `;
                    }
                });

                html += `</div></div></div>`;
                $container.html(html);
                module.exports.fitCardToPanel($container);

                // --- REALTIME EVENT MONITORS ---
                $container.find('.cox-plot-split-pill').on('click', function() {
                    const varName = this.getAttribute('data-var');
                    module.exports.toggleCoxPlotSplitVar(ui, context, varName);
                });

                $container.find('.cox-plot-split-input').on('input change', function() {
                    const varName = this.getAttribute('data-var');
                    const val = this.value.trim();
                    module.exports.updateCoxPlotSplitVal(ui, varName, val);
                });
            });
    },

    toggleCoxPlotSplitVar: function(ui, context, varName) {
        if (!ui.plotSpecs) return;
        let specs = { xRange: "", splitVars: {} };
        try {
            const raw = ui.plotSpecs.getValue();
            if (raw) specs = Object.assign(specs, JSON.parse(raw));
        } catch(e) {}

        if (!specs.splitVars) specs.splitVars = {};
        if (Object.prototype.hasOwnProperty.call(specs.splitVars, varName)) {
            delete specs.splitVars[varName];
        } else {
            specs.splitVars[varName] = "";
        }

        ui.plotSpecs.setValue(JSON.stringify(specs));
        module.exports.renderCoxPlotPanel(ui, context);
    },

    updateCoxPlotSplitVal: function(ui, varName, val) {
        if (!ui.plotSpecs) return;
        let specs = { xRange: "", splitVars: {} };
        try {
            const raw = ui.plotSpecs.getValue();
            if (raw) specs = Object.assign(specs, JSON.parse(raw));
        } catch(e) {}

        if (!specs.splitVars) specs.splitVars = {};
        specs.splitVars[varName] = val;

        ui.plotSpecs.setValue(JSON.stringify(specs));
    },
    
    
    // =========================================================================
    // SHARED STYLES & RENDERER FOR POWER & SAMPLE SIZE PANELS
    // =========================================================================
    getSharedPowerStyles: function(labelWidth = '145px') {
        return `
            <style>
                .pwr-panel {
                    display: flex; flex-direction: column; gap: 8px;
                    padding: 4px 0; font-family: inherit; width: 100%;
                    box-sizing: border-box; margin-bottom: 8px;
                }
                .pwr-row {
                    display: flex; align-items: center; gap: 10px;
                    min-height: 26px;
                }
                .pwr-label {
                    font-size: 12px; font-weight: 500; color: #333;
                    width: ${labelWidth}; flex-shrink: 0;
                }
                .pwr-select {
                    font-family: inherit; font-size: 12px; color: #222 !important;
                    background-color: #ffffff !important;
                    border: 1px solid #cbd5e1 !important;
                    border-radius: 4px !important; height: 26px; padding: 2px 8px !important;
                    min-width: 165px; cursor: pointer; box-sizing: border-box;
                }
                .pwr-input {
                    font-family: inherit; font-size: 12px; color: #222 !important;
                    background-color: #ffffff !important;
                    border: 1px solid #cbd5e1 !important;
                    border-radius: 4px !important; height: 26px; padding: 2px 8px !important;
                    flex: 1; min-width: 120px; max-width: 240px; box-sizing: border-box;
                }
                .pwr-input-short {
                    width: 90px !important; flex: none !important;
                }
                .pwr-select:focus, .pwr-input:focus {
                    outline: none !important; border-color: #185adb !important;
                }
                .pwr-input:disabled,
                .pwr-input.pwr-disabled {
                    background-color: #e5e7eb !important;
                    color: #9ca3af !important;
                    border-color: #d1d5db !important;
                    cursor: not-allowed !important;
                    font-style: italic !important;
                }
            </style>
        `;
    },

    renderPowerPanel: function(ui, $element, config) {
        let htmlContent = module.exports.getSharedPowerStyles(config.labelWidth) + `<div class="pwr-panel">`;

        // 1. Solve-for selector
        let curSolve = (ui.solvefor && ui.solvefor.value()) ? ui.solvefor.value() : 'n';
        if (ui.solvefor) {
            htmlContent += `
                <div class="pwr-row">
                    <span class="pwr-label">Solve for</span>
                    <select id="pwr-solvefor" class="pwr-select">
                        <option value="n" ${curSolve === 'n' ? 'selected' : ''}>Sample Sizes</option>
                        <option value="${config.effectKey}" ${curSolve === config.effectKey ? 'selected' : ''}>${config.effectSelectTitle}</option>
                        <option value="power" ${curSolve === 'power' ? 'selected' : ''}>Power</option>
                    </select>
                </div>
            `;
        }

        // 2. Parameter rows
        config.fields.forEach(f => {
            if (ui[f.name]) {
                let rawVal = ui[f.name].value();
                let val = (rawVal !== null && rawVal !== undefined) ? String(rawVal) : '';
                let safeVal = module.exports.escapeHtml(val);
                let isSolved = (f.targetKey && curSolve === f.targetKey);

                htmlContent += `
                    <div class="pwr-row">
                        <span class="pwr-label">${f.label}</span>
                        <input
                            type="text"
                            id="pwr-${f.name}"
                            class="pwr-input ${f.short ? 'pwr-input-short' : ''} ${isSolved ? 'pwr-disabled' : ''}"
                            value="${safeVal}"
                            placeholder="${isSolved ? 'Solved for' : f.placeholder}"
                            ${isSolved ? 'disabled' : ''}
                        />
                    </div>
                `;
            }
        });

        htmlContent += `</div>`;
        $element.html(htmlContent);

        // Helper to update disabled state when Solve-For changes
        const updateSolvedState = (solveTarget) => {
            config.fields.forEach(f => {
                if (!f.targetKey || !ui[f.name]) return;
                let $inp = $element.find(`#pwr-${f.name}`);
                let isSolved = (solveTarget === f.targetKey);
                $inp.prop('disabled', isSolved);
                $inp.toggleClass('pwr-disabled', isSolved);
                $inp.attr('placeholder', isSolved ? 'Solved for' : f.placeholder);
            });
        };

        // Bind dropdown -> jamovi option
        if (ui.solvefor) {
            $element.find('#pwr-solvefor').on('change', function() {
                let newTarget = this.value;
                updateSolvedState(newTarget);
                ui.solvefor.setValue(newTarget);
            });
        }

        // Bind text inputs -> jamovi options
        config.fields.forEach(f => {
            if (ui[f.name]) {
                $element.find(`#pwr-${f.name}`).on('input change', function() {
                    ui[f.name].setValue(this.value);
                });
            }
        });
    },

    // =========================================================================
    // POWER & SAMPLE SIZE INPUT PANEL - MEANS (1-Sample & 2-Sample t)
    // =========================================================================
    power_inputs_creating: function(ui, event) {
        if (!ui.power_inputs) return;
        module.exports.renderPowerPanel(ui, ui.power_inputs.$el, {
            labelWidth: '145px',
            effectKey: 'delta',
            effectSelectTitle: 'Differences',
            fields: [
                { name: 'n',     label: 'Sample sizes',       placeholder: 'e.g., 20, 50',     targetKey: 'n',     short: false },
                { name: 'delta', label: 'Differences',        placeholder: 'e.g., 0.5, 1.0',   targetKey: 'delta', short: false },
                { name: 'power', label: 'Power',              placeholder: 'e.g., 0.80, 0.90', targetKey: 'power', short: false },
                { name: 'sd',    label: 'Standard deviation', placeholder: 'e.g., 1.5',        targetKey: null,    short: true  }
            ]
        });
    },

    // =========================================================================
    // POWER & SAMPLE SIZE INPUT PANEL - ONE PROPORTION
    // =========================================================================
    power1p_inputs_creating: function(ui, event) {
        if (!ui.power1p_inputs) return;
        module.exports.renderPowerPanel(ui, ui.power1p_inputs.$el, {
            labelWidth: '165px',
            effectKey: 'p2',
            effectSelectTitle: 'Alternative Proportion (pₐ)',
            fields: [
                { name: 'n',     label: 'Sample sizes',                 placeholder: 'e.g., 50, 100',  targetKey: 'n',     short: false },
                { name: 'p2',    label: 'Alternative proportion (pₐ)', placeholder: 'e.g., 0.3, 0.4', targetKey: 'p2',    short: false },
                { name: 'power', label: 'Power',                        placeholder: 'e.g., 0.80, 0.90', targetKey: 'power', short: false },
                { name: 'p1',    label: 'Null proportion (p₀)',         placeholder: 'e.g., 0.2',      targetKey: null,    short: true  }
            ]
        });
    },

    // =========================================================================
    // POWER & SAMPLE SIZE INPUT PANEL - TWO PROPORTIONS
    // =========================================================================
    power2p_inputs_creating: function(ui, event) {
        if (!ui.power2p_inputs) return;
        module.exports.renderPowerPanel(ui, ui.power2p_inputs.$el, {
            labelWidth: '175px',
            effectKey: 'p2',
            effectSelectTitle: 'Comparison Proportions (p2)',
            fields: [
                { name: 'n',     label: 'Sample sizes',                 placeholder: 'e.g., 50, 100',  targetKey: 'n',     short: false },
                { name: 'p2',    label: 'Comparison proportions (p2)',  placeholder: 'e.g., 0.3, 0.4', targetKey: 'p2',    short: false },
                { name: 'power', label: 'Power',                        placeholder: 'e.g., 0.80, 0.90', targetKey: 'power', short: false },
                { name: 'p1',    label: 'Control proportion (p1)',      placeholder: 'e.g., 0.2',      targetKey: null,    short: true  }
            ]
        });
    },
    
    // =========================================================================
    // 10. LIFECYCLE MEMORY SYNC & RESTORE
    // =========================================================================
    view_loaded: function(ui, event) {
        module.exports.updateInputModeVisibility(ui);

        // Safely trigger all renders if their containers exist in the current UI
        if (ui.size_inputs && ui.size_inputs.$el) module.exports.size_inputs_creating(ui, event);
        if (ui.decimal_inputs && ui.decimal_inputs.$el) module.exports.decimal_inputs_creating(ui, event);
        if (ui.smooth_container && ui.smooth_container.$el) module.exports.smooth_container_creating(ui, event);
        if (ui.plotLabels && ui.plotLabels.$el) module.exports.renderLabelsPanel(ui);
        if (ui.table_input_container && ui.table_input_container.$el) module.exports.renderMatrixGrid(ui);
        if (ui.summary_input_container && ui.summary_input_container.$el) module.exports.renderSummaryInput(ui);
        if (ui.summary_2g_input_container && ui.summary_2g_input_container.$el) module.exports.renderSummary2GInput(ui);
        if (ui.summary_p_input_container && ui.summary_p_input_container.$el) module.exports.renderSummaryPInput(ui);
        if (ui.summary_p_2g_input_container && ui.summary_p_2g_input_container.$el) module.exports.renderSummaryP2GInput(ui);
        if (ui.tableControl && ui.tableControl.$el) module.exports.renderTablePanel(ui);
        if (ui.sig_inputs && ui.sig_inputs.$el) module.exports.sig_inputs_creating(ui, event);
        if (ui.power_inputs && ui.power_inputs.$el) module.exports.power_inputs_creating(ui, event);
        if (ui.power1p_inputs && ui.power1p_inputs.$el) module.exports.power1p_inputs_creating(ui, event);
        if (ui.power2p_inputs && ui.power2p_inputs.$el) module.exports.power2p_inputs_creating(ui, event);
        
        // Safely trigger Regression renders if their containers exist in the current UI
        if (ui.interactionsControl && ui.interactionsControl.$el) module.exports.renderMatrix(ui);
        if (ui.predictionControl && ui.predictionControl.$el) module.exports.renderPredictionPanel(ui, this);
        if (ui.coxPredictionControl && ui.coxPredictionControl.$el) module.exports.renderCoxPredictionPanel(ui, this);
        if (ui.refLevelsControl && ui.refLevelsControl.$el) module.exports.renderRefLevelsPanel(ui, this);
        if (ui.plotControl && ui.plotControl.$el) module.exports.renderPlotPanel(ui, this);
        if (ui.coxPlotControl && ui.coxPlotControl.$el) module.exports.renderCoxPlotPanel(ui, this);
        
        window.addEventListener('resize', () => {
            if (ui.tableControl && ui.tableControl.$el) module.exports.fitCardToPanel(ui.tableControl.$el);
            if (ui.interactionsControl && ui.interactionsControl.$el) module.exports.fitCardToPanel(ui.interactionsControl.$el);
            if (ui.predictionControl && ui.predictionControl.$el) module.exports.fitCardToPanel(ui.predictionControl.$el);
            if (ui.coxPredictionControl && ui.coxPredictionControl.$el) module.exports.fitCardToPanel(ui.coxPredictionControl.$el);            if (ui.refLevelsControl && ui.refLevelsControl.$el) module.exports.fitCardToPanel(ui.refLevelsControl.$el);
            if (ui.plotControl && ui.plotControl.$el) module.exports.fitCardToPanel(ui.plotControl.$el);
            if (ui.coxPlotControl && ui.coxPlotControl.$el) module.exports.fitCardToPanel(ui.coxPlotControl.$el);
        });
    }
};