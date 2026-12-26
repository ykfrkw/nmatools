// Purpose: send edits of the outcome table to Shiny, and reorder outcomes and
//          treatments by drag and drop or with the arrow keys.
// Inputs: fields with data-field and data-row, buttons with data-remove, and
//         handles with data-drag ("outcomes", "columns" or "treatments").
// Outputs: the inputs module_e-edit, module_e-remove and module_e-move.
// Depends: module_E_outcomes.R, _outcomes_figures.R, outcomes.css.
(function() {
  const send = (name, value) => Shiny.setInputValue("module_e-" + name, value, {priority: "event"});

  $(document).on("change", ".outcome-table [data-field]", function() {
    send("edit", {row: Number(this.dataset.row), field: this.dataset.field, value: this.value});
  });
  $(document).on("click", ".outcome-table [data-remove]", function() {
    send("remove", Number(this.dataset.remove));
  });

  // The movable parts next to a handle: a row, or all cells of a column.
  function findItems(handle) {
    const list = handle.closest(".drag-list");
    if (list) return Array.from(list.children).map(item => [item]);
    const table = handle.closest("table");
    const rows = Array.from(table.tBodies[0].rows);
    // League table: a treatment has one or two rows, and its column moves only
    // when the server draws the table again.
    if (table.matches(".league-table")) {
      const size = handle.closest("th").rowSpan;
      return rows.filter((_, i) => i % size === 0)
        .map((_, i) => rows.slice(i * size, (i + 1) * size));
    }
    if (handle.dataset.drag !== "columns") return rows.map(row => [row]);
    const headers = Array.from(table.tHead.rows[0].cells).slice(1);
    return headers.map((header, i) => [header].concat(rows.map(row => row.cells[i + 1])));
  }
  const findIndex = (items, handle) => items.findIndex(parts => parts[0].contains(handle));

  function moveIndex(count, from, to) {
    const order = Array.from({length: count}, (_, i) => i);
    order.splice(to, 0, order.splice(from, 1)[0]);
    return order;
  }

  // Put the parts in their new places at once, then tell the server.
  function applyOrder(what, items, order) {
    if (!items[0][0].closest(".league-table")) items[0].forEach((_, part) => {
      const parent = items[0][part].parentNode;
      order.forEach(i => parent.appendChild(items[i][part]));
    });
    send("move", {what: what === "columns" ? "outcomes" : what, order: order.map(i => i + 1)});
  }

  let drag = null;
  function startDrag(event) {
    if (event.button !== 0 || drag) return;
    const handle = event.currentTarget;
    const items = findItems(handle);
    if (items.length < 2) return;
    event.preventDefault();
    handle.focus({preventScroll: true});
    const isColumn = handle.dataset.drag === "columns";
    const table = handle.closest("table, .drag-list");
    drag = {
      what: handle.dataset.drag, items: items, table: table, isColumn: isColumn,
      from: findIndex(items, handle), start: isColumn ? event.clientX : event.clientY,
      boxes: items.map(parts => {
        const box = parts[0].getBoundingClientRect();
        if (isColumn) return {start: box.left, size: box.width};
        return {start: box.top, size: parts[parts.length - 1].getBoundingClientRect().bottom - box.top};
      })
    };
    drag.to = drag.from;
    table.classList.add("is-dragging");
    items.forEach(parts => parts.forEach(part => part.classList.add("drag-part")));
    items[drag.from].forEach(part => part.classList.add("drag-lifted"));
  }

  function shift(parts, distance, isColumn) {
    const value = distance ? `translate${isColumn ? "X" : "Y"}(${distance}px)` : "";
    parts.forEach(part => { part.style.transform = value; });
  }

  function moveDrag(event) {
    if (!drag) return;
    const {items, boxes, from, isColumn} = drag;
    const last = boxes[boxes.length - 1];
    const own = boxes[from];
    const pointer = (isColumn ? event.clientX : event.clientY) - drag.start;
    const distance = Math.min(Math.max(pointer, boxes[0].start - own.start),
                              last.start + last.size - own.start - own.size);
    const isPassed = (box, i) => i < from ? own.start + distance < box.start + box.size / 2
      : own.start + own.size + distance > box.start + box.size / 2;
    const before = boxes.filter((box, i) => i < from && isPassed(box, i)).length;
    const after = boxes.filter((box, i) => i > from && isPassed(box, i)).length;
    drag.to = from - before + after;
    items.forEach((parts, i) => {
      if (i === from) return shift(parts, distance, isColumn);
      const makesRoom = (i < from && i >= drag.to) || (i > from && i <= drag.to);
      shift(parts, makesRoom ? (i < from ? own.size : -own.size) : 0, isColumn);
    });
  }

  function endDrag(isDropped) {
    if (!drag) return;
    const {items, table, from, to, what} = drag;
    drag = null;
    table.classList.remove("is-dragging");
    items.forEach(parts => parts.forEach(part => {
      part.classList.remove("drag-part", "drag-lifted");
      part.style.transform = "";
    }));
    if (isDropped && from !== to) applyOrder(what, items, moveIndex(items.length, from, to));
  }

  $(document).on("pointerdown", "[data-drag]", startDrag);
  document.addEventListener("pointermove", moveDrag);
  document.addEventListener("pointerup", () => endDrag(true));
  document.addEventListener("pointercancel", () => endDrag(false));

  // Keyboard: the arrow keys move by one place; the focus follows the item.
  let refocus = null;
  document.addEventListener("keydown", event => {
    if (event.key === "Escape") return endDrag(false);
    const handle = event.target.closest && event.target.closest("[data-drag]");
    if (!handle || drag) return;
    const keys = handle.dataset.drag === "columns" ? ["ArrowLeft", "ArrowRight"] : ["ArrowUp", "ArrowDown"];
    const step = keys.indexOf(event.key);
    if (step < 0) return;
    event.preventDefault();
    const items = findItems(handle);
    const from = findIndex(items, handle);
    const to = from + (step ? 1 : -1);
    if (to < 0 || to >= items.length) return;
    const output = handle.closest(".shiny-html-output").id;
    refocus = {output: output, what: handle.dataset.drag, index: to};
    applyOrder(handle.dataset.drag, items, moveIndex(items.length, from, to));
    handle.focus();
  });
  $(document).on("shiny:value", event => {
    if (!refocus || refocus.output !== event.name) return;
    const {output, what, index} = refocus;
    refocus = null;
    setTimeout(() => {
      const handle = document.querySelectorAll(`#${output} [data-drag="${what}"]`)[index];
      if (handle) handle.focus();
    }, 0);
  });
})();
