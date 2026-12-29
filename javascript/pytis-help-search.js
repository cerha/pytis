/* -*- coding: utf-8 -*-
 *
 * Copyright (C) 2026 Tomáš Cerha <t.cerha@gmail.com>
 * This program is free software; you can redistribute it and/or modify
 * it under the terms of the GNU General Public License as published by
 * the Free Software Foundation; either version 2 of the License, or
 * (at your option) any later version.
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License
 * along with this program.  If not, see <http://www.gnu.org/licenses/>.
 */


/*jshint browser: true, esversion: 6 */

"use strict"

/* Searching in the help exported to static HTML files.
 *
 * The script displays the results in the page 'search.html' written by
 * 'pytis.help.static.export_html()'.  The searched data are in the variable
 * 'pytis_help_index' defined by a separate script, because pages opened from
 * a local disk are not allowed to read other files.
 *
 * The rules of matching and sorting and the excerpts must correspond to
 * 'HelpIndex.search()' and 'HelpResult' in 'pytis/help/search.py', which are
 * used by the help browser of the application ('pytis/help/test.py' compares
 * the results of both).
 *
 */
window.pytis_help_search = (function () {
    const PAGES = ['topic', 'guide', 'view']

    function fold(string) {
        return string.normalize('NFD').replace(/[\u0300-\u036f]/g, '').toLowerCase()
            .split(/\s+/).filter(x => x).join(' ')
    }

    function compare(a, b) {
        // Compare the sort keys (arrays of the same length).
        for (let i = 0; i < a.length; i++) {
            if (a[i] !== b[i]) {
                return a[i] < b[i] ? -1 : 1
            }
        }
        return 0
    }

    function word_patterns(words, prefixes) {
        // See '_word_patterns()' in 'pytis/help/search.py'.
        let escape = string => string.replace(/[.*+?^${}()|[\]\\]/g, '\\$&')
        return words.map(function (word) {
            // The words are cut by characters (not UTF-16 units) as in Python.
            let chars = Array.from(word)
            let length = Math.max(Math.floor((2 * chars.length + 2) / 3), 4)
            let prefix = escape(chars.slice(0, length).join(''))
            return (prefixes ? '(?<![a-z0-9])' + prefix + '[a-z0-9]*|' : '') + escape(word)
        })
    }

    function match_item(item, title, text, views, patterns) {
        // Return the rank and the names of the views of an item matching all
        // patterns (or null).
        let specs = item.specs || []
        let others = patterns.filter(pattern => !pattern.test(title))
        if (!others.length) {
            return [0, specs]
        }
        if (others.length < patterns.length && item.kind !== 'view') {
            // Words such as "invoice date" may mean the field of a view.
            let matching = specs.filter(
                name => others.every(pattern => pattern.test(views.get(name) || '')))
            if (matching.length) {
                return [1, matching]
            }
        }
        return others.every(pattern => pattern.test(text)) ? [2, specs] : null
    }

    function search(index, query, limit) {
        // Return the found items as objects with the attributes 'item',
        // 'specs' (names of the views), 'more' and 'prefixes' (true when the
        // item only contains words beginning the same way as the searched ones).
        let words = fold(query).split(' ').filter(x => x)
        if (!words.length) {
            return []
        }
        let menu = new Set(index.menu)
        let folded = index.items.map(item => [fold(item.title), fold(item.text)])
        let views = new Map()
        index.items.forEach(function (item, i) {
            if (item.kind === 'view') {
                item.specs.forEach(name => views.set(name, folded[i][0]))
            }
        })
        let phrase = words.join(' ')
        let [exact, similar] = [false, true].map(
            prefixes => word_patterns(words, prefixes).map(pattern => new RegExp(pattern)))
        let found = []
        index.items.forEach(function (item, i) {
            let [title, text] = folded[i]
            let match = match_item(item, title, text, views, exact)
            let prefixes = !match
            match = match || match_item(item, title, text, views, similar)
            if (!match) {
                return
            }
            let [rank, specs] = match
            specs = specs.filter(name => menu.has(name)).concat(specs.filter(name => !menu.has(name)))
            found.push({
                key: [prefixes, rank, !PAGES.includes(item.kind), title !== phrase,
                      specs.length > 0 && !menu.has(specs[0]), title],
                item: item, specs: specs.slice(0, 3), more: specs.length > 3, prefixes: prefixes,
            })
        })
        return found.sort((a, b) => compare(a.key, b.key)).slice(0, limit)
    }

    function excerpt(text, query, length, prefixes) {
        // Return the part of the text around the first of the searched words
        // as an array of pairs [text, found].
        let folded = ''
        let positions = []
        for (let i = 0; i < text.length; i++) {
            let char = text[i].normalize('NFD').replace(/[\u0300-\u036f]/g, '').toLowerCase()
            folded += char
            for (let j = 0; j < char.length; j++) {
                positions.push(i)
            }
        }
        let words = fold(query).split(' ').sort((a, b) => b.length - a.length)
        let regexp = new RegExp(word_patterns(words, prefixes).join('|'), 'g')
        let matches = []
        for (let match = regexp.exec(folded); match && match[0]; match = regexp.exec(folded)) {
            matches.push([positions[match.index],
                          positions[match.index + match[0].length - 1] + 1])
        }
        let start = matches.length ? Math.max(matches[0][0] - Math.floor(length / 3), 0) : 0
        if (start) {
            // Start by a whole word.
            start = text.lastIndexOf(' ', start - 1) + 1
        }
        let end = start + length
        end = end >= text.length ? text.length : Math.max(text.lastIndexOf(' ', end - 1), start + 1)
        let result = start ? [['\u2026 ', false]] : []
        let position = start
        for (let [match_start, match_end] of matches) {
            if (match_end > end) {
                break
            }
            if (match_start > position) {
                result.push([text.slice(position, match_start), false])
            }
            result.push([text.slice(match_start, match_end), true])
            position = match_end
        }
        if (position < end) {
            result.push([text.slice(position, end), false])
        }
        if (end < text.length) {
            result.push([' \u2026', false])
        }
        return result
    }

    function uri(index, item, spec_name) {
        // Return the relative URI of the item (within given view).
        if (!item.specs) {
            return item.page
        }
        let fragment = item.id === null ? '' : '#' + item.kind + '-' + item.id
        return index.pages[spec_name] + fragment
    }

    function element(tag, ...content) {
        let result = document.createElement(tag)
        result.append(...content)
        return result
    }

    function link(href, title) {
        let result = element('a', title)
        result.setAttribute('href', href)
        return result
    }

    function render(index, query, {item, specs, more, prefixes}) {
        let location = [index.texts[item.kind]]
        if (!PAGES.includes(item.kind)) {
            specs.forEach(function (name, i) {
                location.push(i ? ', ' : ': ', link(uri(index, item, name), index.views[name] || name))
            })
            if (more) {
                location.push(', ', index.texts.more)
            }
        }
        let result = element(
            'div',
            element('h2', link(uri(index, item, specs[0]), item.title || index.texts.untitled)),
            element('p', ...location),
            element('p', ...excerpt(item.text, query, 200, prefixes).map(
                ([text, found]) => found ? element('strong', text) : text))
        )
        result.className = 'search-result'
        return result
    }

    function display(index, container) {
        // Display the results of the query given by the URI of the page.
        let query = (new URLSearchParams(window.location.search).get('q') || '').trim()
        let input = document.querySelector('.help-search input')
        if (!query) {
            input.focus()
            return
        }
        input.value = query
        document.title = query + ' \u2013 ' + document.title
        let results = search(index, query, index.limit)
        let summary = index.texts[!results.length ? 'none'
                                  : results.length < index.limit ? 'all' : 'limited']
        let values = {query: query, count: results.length}
        container.append(
            element('p', summary.replace(/%\((\w+)\)s/g, (match, name) => values[name])),
            ...results.map(result => render(index, query, result))
        )
    }

    if (window.document) {
        document.addEventListener('DOMContentLoaded', function () {
            let container = document.getElementById('help-search-results')
            if (container) {
                display(window.pytis_help_index, container)
            }
        })
    }

    return {search: search, excerpt: excerpt, uri: uri}
}())
