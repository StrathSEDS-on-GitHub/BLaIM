var REGISTRY = {};
const ITEMS = {{ all_items | json | safe }}.map(data => ({ data, label: data.name }));
