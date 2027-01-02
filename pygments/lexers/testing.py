"""
    pygments.lexers.testing
    ~~~~~~~~~~~~~~~~~~~~~~~

    Lexers for testing languages.

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

from pygments.lexer import RegexLexer, include, bygroups, default
from pygments.token import Comment, Keyword, Name, String, Number, Generic, Text

__all__ = ['GherkinLexer', 'TAPLexer']


class GherkinLexer(RegexLexer):
    """
    For Gherkin syntax.
    """
    name = 'Gherkin'
    aliases = ['gherkin', 'cucumber']
    filenames = ['*.feature']
    mimetypes = ['text/x-gherkin']
    url = 'https://cucumber.io/docs/gherkin'
    version_added = '1.2'

    feature_keywords = '^([ \\t]*)(기능|機能|功能|フィーチャ|خاصية|תכונה|Функціонал|Функционалност|Функционал|Фича|Особина|Могућност|Özellik|Właściwość|Tính năng|Trajto|Savybė|Požiadavka|Požadavek|Osobina|Ominaisuus|Omadus|OH HAI|Mogućnost|Mogucnost|Jellemző|Fīča|Funzionalità|Funktionalität|Funkcionalnost|Funkcionalitāte|Funcționalitate|Functionaliteit|Functionalitate|Funcionalitat|Funcionalidade|Fonctionnalité|Fitur|Feature|Egenskap|Egenskab|Crikey|Característica|Arwedd)(:)(.*)$'
    feature_element_keywords = '^([ \\t]*)(시나리오 개요|시나리오|배경|背景|場景大綱|場景|场景大纲|场景|劇本大綱|劇本|剧本大纲|剧本|テンプレ|シナリオテンプレート|シナリオテンプレ|シナリオアウトライン|シナリオ|سيناريو مخطط|سيناريو|الخلفية|תרחיש|תבנית תרחיש|רקע|Тарих|Сценарій|Сценарио|Сценарий структураси|Сценарий|Структура сценарію|Структура сценарија|Структура сценария|Скица|Рамка на сценарий|Пример|Предыстория|Предистория|Позадина|Передумова|Основа|Концепт|Контекст|Założenia|Wharrimean is|Tình huống|The thing of it is|Tausta|Taust|Tapausaihio|Tapaus|Szenariogrundriss|Szenario|Szablon scenariusza|Stsenaarium|Struktura scenarija|Skica|Skenario konsep|Skenario|Situācija|Senaryo taslağı|Senaryo|Scénář|Scénario|Schema dello scenario|Scenārijs pēc parauga|Scenārijs|Scenár|Scenaro|Scenariusz|Scenariul de şablon|Scenariul de sablon|Scenariu|Scenario Outline|Scenario Template|Scenario Amlinellol|Example|Scenario|Scenarijus|Scenarijaus šablonas|Scenarij|Scenarie|Rule|Rerefons|Raamstsenaarium|Primer|Pozadí|Pozadina|Pozadie|Plan du scénario|Plan du Scénario|Osnova scénáře|Osnova|Náčrt Scénáře|Náčrt Scenáru|Mate|MISHUN SRSLY|MISHUN|Kịch bản|Konturo de la scenaro|Kontext|Konteksts|Kontekstas|Kontekst|Koncept|Khung tình huống|Khung kịch bản|Háttér|Grundlage|Geçmiş|Forgatókönyv vázlat|Forgatókönyv|Fono|Esquema do Cenário|Esquema do Cenario|Esquema del escenario|Esquema de l\'escenari|Escenario|Escenari|Dis is what went down|Dasar|Contexto|Contexte|Contesto|Condiţii|Conditii|Cenário|Cenario|Cefndir|Bối cảnh|Blokes|Bakgrunn|Bakgrund|Baggrund|Background|B4|Antecedents|Antecedentes|All y\'all|Achtergrond|Abstrakt Scenario|Abstract Scenario)(:)(.*)$'
    examples_keywords = '^([ \\t]*)(예|例子|例|サンプル|امثلة|דוגמאות|Сценарији|Примери|Приклади|Мисоллар|Значения|Örnekler|Voorbeelden|Variantai|Tapaukset|Scenarios|Scenariji|Scenarijai|Příklady|Példák|Príklady|Przykłady|Primjeri|Primeri|Piemēri|Pavyzdžiai|Paraugs|Juhtumid|Exemplos|Exemples|Exemplele|Exempel|Examples|Esempi|Enghreifftiau|Ekzemploj|Eksempler|Ejemplos|EXAMPLZ|Dữ liệu|Contoh|Cobber|Beispiele)(:)(.*)$'
    step_keywords = '^([ \\t]*)(하지만|조건|먼저|만일|만약|단|그리고|그러면|那麼|那么|而且|當|当|前提|假設|假设|假如|假定|但是|但し|並且|并且|同時|同时|もし|ならば|ただし|しかし|かつ|و |متى |لكن |عندما |ثم |بفرض |اذاً |כאשר |וגם |בהינתן |אזי |אז |אבל |Якщо |Унда |То |Припустимо, що |Припустимо |Онда |Но |Нехай |Лекин |Когато |Када |Кад |К тому же |И |Задато |Задати |Задате |Если |Допустим |Дадено |Ва |Бирок |Аммо |Али |Але |Агар |А |І |Și |És |Zatati |Zakładając |Zadato |Zadate |Zadano |Zadani |Zadan |Youse know when youse got |Youse know like when |Yna |Ya know how |Ya gotta |Y |Wun |Wtedy |When y\'all |When |Wenn |WEN |Và |Ve |Und |Un |Thì |Then y\'all |Then |Tapi |Tak |Tada |Tad |Så |Stel |Soit |Siis |Si |Sed |Se |Quando |Quand |Quan |Pryd |Pokud |Pokiaľ |Però |Pero |Pak |Oraz |Onda |Ond |Oletetaan |Og |Och |O zaman |Når |När |Niin |Nhưng |N |Mutta |Men |Mas |Maka |Majd |Mais |Maar |Ma |Lorsque |Lorsqu\'|Kun |Kuid |Kui |Khi |Keď |Ketika |Když |Kaj |Kai |Kada |Kad |Jeżeli |Ja |Ir |I CAN HAZ |I |Ha |Givun |Givet |Given y\'all |Given |Gitt |Gegeven |Gegeben sei |Fakat |Eğer ki |Etant donné |Et |Então |Entonces |Entao |En |Eeldades |E |Duota |Dun |Donitaĵo |Donat |Donada |Do |Diyelim ki |Dengan |Den youse gotta |De |Dato |Dar |Dann |Dan |Dado |Dacă |Daca |DEN |Când |Cuando |Cho |Cept |Cand |Cal |But y\'all |But |Buh |Biết |Bet |BUT |Atès |Atunci |Atesa |Anrhegedig a |Angenommen |And y\'all |And |An |Ama |Als |Alors |Allora |Ali |Aleshores |Ale |Akkor |Aber |AN |A také |A |\\* )'

    # A rule that starts with a run of blanks (whitespace except newlines)
    # matches it whole from its first blank, so there is no point in retrying
    # it from each later blank.
    blank = r'[^\S\n]'
    blank_run_start = r'(?<!' + blank + r')'

    tokens = {
        'comments': [
            (r'^[ \t]*#.*$', Comment),
        ],
        # Tags are on a line of their own, so that an ``@`` in the text of a
        # description is no tag.
        'tags': [
            (r'^([ \t]*)(@[^@\r\n\t ]+)', bygroups(Text, Name.Tag), 'tag_line'),
        ],
        'tag_line': [
            (r'([ \t]+)(@[^@\r\n\t ]+)', bygroups(Text, Name.Tag)),
            default('#pop'),
        ],
        'feature_elements': [
            (step_keywords, bygroups(Text, Keyword), "step_content_stack"),
            # A `Rule` groups scenarios, so scenario and examples keywords
            # may nest inside a scenario section.
            include('scenario_sections_on_stack'),
            include('comments'),
            include('tags'),
            (r"\s|.", Text),
        ],
        'feature_elements_on_stack': [
            (step_keywords, bygroups(Text, Keyword), "#pop"),
            include('scenario_sections_on_stack'),
            include('comments'),
            include('tags'),
            (r"\s|.", Text),
        ],
        'examples_table': [
            (blank_run_start + '(' + blank + r'+)(\|)',
             bygroups(Text, Keyword), 'examples_table_header'),
            include('comments'),
            (r"\s|.", Text),
        ],
        'examples_table_header': [
            (blank_run_start + '(' + blank + r'*)(\|)(\s*$)',
             bygroups(Text, Keyword, Text), "#pop:2"),
            include('comments'),
            (blank_run_start + '(' + blank + r'*)(\|)',
             bygroups(Text, Keyword)),
            # A column name is a variable; it can have blanks inside.
            (rf'(?:\\\||[^|\s])+(?:{blank}+(?:\\\||[^|\s])+)*', Name.Variable),
            (blank + '+', Text),
            (r'\n', Text),
        ],
        'scenario_sections_on_stack': [
            # Replace the preceding description, even after a Rule or an empty
            # scenario, so the first step always returns to the root state.
            (feature_element_keywords,
             bygroups(Text, Keyword, Keyword, Generic.Subheading),
             ("#pop", "feature_elements_on_stack")),
            # A `Rule` groups scenarios, so an examples table may also
            # appear while a scenario section is still on the stack.
            (examples_keywords,
             bygroups(Text, Keyword, Keyword, Generic.Subheading),
             "examples_table"),
        ],
        'narrative': [
            include('scenario_sections_on_stack'),
            include('comments'),
            include('tags'),
            (r"\s|.", Text),
        ],
        'table_vars': [
            (r'<[^<>]+>', Name.Variable),
        ],
        'numbers': [
            (r'(\d+\.?\d*|\d*\.\d+)([eE][+-]?[0-9]+)?', Number),
        ],
        'string': [
            include('table_vars'),
            (r'\s|.', String),
        ],
        'py_string': [
            (r'"""', Keyword, "#pop"),
            include('string'),
        ],
        'step_content_root': [
            (r"$", Keyword, "#pop"),
            include('step_content'),
        ],
        'step_content_stack': [
            (r"$", Keyword, "#pop:2"),
            include('step_content'),
        ],
        'step_content': [
            (r'"', String, "double_string"),
            include('table_vars'),
            include('numbers'),
            include('comments'),
            (r'\s|.', Text),
        ],
        'table_content': [
            (blank_run_start + '(' + blank + r'*)(\|)(\s*$)',
             bygroups(Text, Keyword, Text), "#pop"),
            include('comments'),
            (r"\\\|", String),
            (blank_run_start + '(' + blank + r'*)(\|)',
             bygroups(Text, Keyword)),
            include('string'),
        ],
        'double_string': [
            (r'"', String, "#pop"),
            include('string'),
        ],
        'root': [
            (r'\n', Text),
            include('comments'),
            (r'"""', Keyword, "py_string"),
            (blank_run_start + '(' + blank + r'+)(\|)',
             bygroups(Text, Keyword), 'table_content'),
            (r'"', String, "double_string"),
            include('table_vars'),
            include('numbers'),
            include('tags'),
            (step_keywords, bygroups(Text, Keyword),
             'step_content_root'),
            (feature_keywords, bygroups(Text, Keyword, Keyword, Generic.Heading),
             'narrative'),
            (feature_element_keywords,
             bygroups(Text, Keyword, Keyword, Generic.Subheading),
             'feature_elements'),
            (examples_keywords,
             bygroups(Text, Keyword, Keyword, Generic.Subheading),
             'examples_table'),
            (r'\s|.', Text),
        ]
    }

    def analyse_text(text):
        return


class TAPLexer(RegexLexer):
    """
    For Test Anything Protocol (TAP) output.
    """
    name = 'TAP'
    url = 'https://testanything.org/'
    aliases = ['tap']
    filenames = ['*.tap']
    version_added = '2.1'

    tokens = {
        'root': [
            # YAML diagnostics may contain text that looks like nested TAP.
            # A block ends at its closing marker or at the next opening
            # marker with the same indentation, so that a run of opening
            # markers without a closing one is not scanned again and again.
            (r'^((?: {4})*  )---\n'
             r'(?:(?!\1---\n)(?=\1|[ \t]*\n).*\n)*?^\1\.\.\.\n', Text),

            # Subtests indent their TAP stream by four spaces per level.
            # A TAP version may be specified.
            (r'^((?: {4})*)(TAP version \d+\n)',
             bygroups(Text, Name.Namespace)),

            # Specify a plan with a plan line.
            (r'^((?: {4})*)(1\.\.\d+)',
             bygroups(Text, Keyword.Declaration), 'plan'),

            # A test failure
            (r'^((?: {4})*)(not ok)([^\S\n]*)(\d*)',
             bygroups(Text, Generic.Error, Text, Number.Integer), 'test'),

            # A test success
            (r'^((?: {4})*)(ok)([^\S\n]*)(\d*)',
             bygroups(Text, Keyword.Reserved, Text, Number.Integer), 'test'),

            # Diagnostics start with a hash.
            (r'^((?: {4})*)(#.*\n)', bygroups(Text, Comment)),

            # TAP's version of an abort statement.
            (r'^((?: {4})*)(Bail out!.*\n)', bygroups(Text, Generic.Error)),

            # TAP ignores any unrecognized lines.
            (r'^.*\n', Text),
        ],
        'plan': [
            # Consume whitespace (but not newline).
            (r'[^\S\n]+', Text),

            # A plan may have a directive with it.
            (r'#', Comment, 'directive'),

            # Or it could just end.
            (r'\n', Comment, '#pop'),

            # Anything else is wrong.
            (r'.*\n', Generic.Error, '#pop'),
        ],
        'test': [
            # Consume whitespace (but not newline).
            (r'[^\S\n]+', Text),

            # A test may have a directive with it.
            (r'#', Comment, 'directive'),

            (r'\S+', Text),

            (r'\n', Text, '#pop'),
        ],
        'directive': [
            # Consume whitespace (but not newline).
            (r'[^\S\n]+', Comment),

            # Extract todo items.
            (r'(?i)\bTODO\b', Comment.Preproc),

            # Extract skip items.
            (r'(?i)\bSKIP\S*', Comment.Preproc),

            (r'\S+', Comment),

            (r'\n', Comment, '#pop:2'),
        ],
    }
