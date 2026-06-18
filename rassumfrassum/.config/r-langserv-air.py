"""R preset using {languageserver} and air."""

def servers():
    return [
        ['R', "--slave -e languageserver::run()"],
        ['air', 'language-server']
    ]
