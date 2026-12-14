<img alt="rune logo" src="https://raw.githubusercontent.com/rune-rs/rune/main/assets/icon.png" />
<br>
<a href="https://rune-rs.github.io"><b>Visit the site 🌐</b></a>
&mdash;
<a href="https://rune-rs.github.io/book/"><b>Read the book 📖</b></a>

# {{package.name}}

{% for badge in badges %}
{{badge.html}}
{% endfor %}
<br>
<br>

{{package.description}}
{% if body %}

<br>

{{body}}
{% endif %}
