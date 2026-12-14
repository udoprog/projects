<a href="https://setbac.tv">
    <img src="https://raw.githubusercontent.com/udoprog/OxidizeBot/main/bot/res/icon48.png" title="Oxidize Bot">
</a>
<br>
<a href="https://setbac.tv/" rel="nofollow">Site 🌐</a>
&ndash;
<a href="https://setbac.tv/help" rel="nofollow">Command Help ❓</a>

# {{package.name}}
{% for badge in badges %}
{{badge.markdown}}
{% endfor %}

{{package.description}}

{% if body %}

<br>

{{header_marker -}}
{{body}}
{% endif %}
