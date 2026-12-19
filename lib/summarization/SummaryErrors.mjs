export {
  SummaryErrors
}

class SummaryErrors {
  constructor(keep_items = false) {
    if (typeof keep_items !== 'boolean') {
      throw new TypeError(`Expected argument keep_items to be of type boolean, got: ${keep_items}`);
    }

    this.keep_items = keep_items;
    this.groups = new Map();
  }

  record(dropped, reason, agent, item) {
    const group_key = JSON.stringify([dropped, reason, agent]);
    let group = this.groups.get(group_key);
    if (group === undefined) {
      group = { dropped: dropped, reason: reason, agent: agent, count: 0, items: new Map() };
      this.groups.set(group_key, group);
    }
    group.count += 1;
    if (this.keep_items) {
      group.items.set(JSON.stringify(item), item);
    }
  }

  counts() {
    return [...this.groups.values()].map((group) => {
      return { dropped: group.dropped, reason: group.reason, agent: group.agent, count: group.count };
    });
  }

  to_obj() {
    if (!this.keep_items) return [];
    return [...this.groups.values()].map((group) => {
      return {
        dropped: group.dropped,
        reason: group.reason,
        agent: group.agent,
        count: group.count,
        items: [...group.items.values()]
      };
    });
  }
}
