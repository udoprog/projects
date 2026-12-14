<img alt="rune logo" src="https://raw.githubusercontent.com/rune-rs/rune/main/assets/icon.png" />
<br>
{% for badge in badges %}
{{badge.html}}
{% endfor %}
<br>
{% if package.rust_version %}
Minimum support: Rust <b>{{package.rust_version}}+</b>.
<br>
{% endif %}
<br>
<a href="https://rune-rs.github.io"><b>Visit the site 🌐</b></a>
&mdash;
<a href="https://rune-rs.github.io/book/"><b>Read the book 📖</b></a>
<br>
<br>

{{package.description}}
{% if body %}

<br>

{{header_marker -}}
{{body}}
{% endif %}
