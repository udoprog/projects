<img src="https://raw.githubusercontent.com/udoprog/OxidizeBot/main/bot/res/icon48.png" title="Oxidize Bot">
<br>
{% for badge in badges %}
{{badge.html}}
{% endfor %}
<br>
<a href="https://setbac.tv/" rel="nofollow">Site 🌐</a>
&ndash;
<a href="https://setbac.tv/help" rel="nofollow">Command Help ❓</a>

<br>
<br>

{{package.description}}

{% if body %}

<br>

{{header_marker -}}
{{body}}
{% endif %}
