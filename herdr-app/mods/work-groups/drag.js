const contains = (bounds, point) => bounds && point.x >= bounds.x && point.y >= bounds.y
  && point.x < bounds.x + bounds.width && point.y < bounds.y + bounds.height;

export function updateDrag(drag, event) {
  if (!drag || event.pressed_button !== "left") return null;
  return { ...drag, position: event.position,
    active: drag.active || Math.hypot(event.position.x - drag.start.x, event.position.y - drag.start.y) >= 6 };
}

/** Hit-test rows before section backgrounds, and never accept a drop outside the list. */
export function dragTarget(drag, position, viewport, targets) {
  if (!drag?.active || !contains(viewport, position)) return null;
  if (drag.type === "session") {
    const row = targets.find(target => target.type === "session" && contains(target.bounds, position));
    if (row) {
      if (row.key === drag.key) return null;
      if (row.isAgent !== drag.isAgent) return { type: "group", id: row.groupId };
      return { type: "session", key: row.key, groupId: row.groupId, after: position.y >= row.bounds.y + row.bounds.height / 2 };
    }
  }
  const group = targets.find(target => target.type === "group" && contains(target.bounds, position));
  if (!group || (drag.type === "group" && (group.id === drag.id || group.general))) return null;
  return { type: "group", id: group.id, after: drag.type === "group" && position.y >= group.bounds.y + group.bounds.height / 2 };
}
