{%- set file = load_data(path="generated/aws-grants.json") -%}
| Action | Resource | Purpose |
|---|---|---|
{% for grant in file.roles[role] -%}
| `{{ grant.action }}` | {% for id in grant.resources %}{{ file.resources[id] }}{% if not loop.last %}<br>{% endif %}{% endfor %}{% if grant.condition %}<br>Condition: `{{ grant.condition | json_encode }}`{% endif %} | {{ grant.purpose }}{% if grant.when %}. Only when {{ file.when[grant.when] }}{% endif %} |
{% endfor %}
