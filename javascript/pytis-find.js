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

/* Searching for text in the page displayed in the wx help browser.
 *
 * The script is run in each loaded page by 'pytis.form.Browser', which calls
 * the functions of 'window.pytis_find'.  The method 'wx.html2.WebView.Find()'
 * is not used, because it behaves differently on each platform, finds the
 * texts of the navigation menu too and doesn't find the texts of collapsed
 * parts of the page.
 *
 * The case, diacritics and the amount of whitespace are ignored.
 *
 */
window.pytis_find = window.pytis_find || (function () {
    const IGNORED = 'script, style, template, .table-of-contents'
    const COLLAPSED = '.collapsible-pane-widget.collapsed, .collapsible-section-widget.collapsed'
    const highlights = window.CSS && CSS.highlights && window.Highlight ? CSS.highlights : null

    let content = null  // The searched text, see 'read_content()'.
    let query = ''      // The last searched text.
    let matches = []    // Positions of the matches in the searched text.
    let current = -1    // Index of the current match.

    function fold(string) {
        return string.normalize('NFD').replace(/[\u0300-\u036f\u00ad]/g, '').toLowerCase()
    }

    function block(node) {
        // Return the nearest block element containing given text node.
        let element = node.parentElement
        while (element.parentElement && /^(inline|contents)/.test(getComputedStyle(element).display)) {
            element = element.parentElement
        }
        return element
    }

    function read_content() {
        // Return the folded text of the page and the position of each of its
        // characters in the document.  Blocks are separated by newlines, so
        // that a match doesn't span more of them.
        let result = {text: '', nodes: [], offsets: []}
        let chars = []
        let add = function (char, node, offset) {
            chars.push(char)
            result.nodes.push(node)
            result.offsets.push(offset)
        }
        let roots = document.querySelectorAll('#heading, #content')
        for (let root of roots.length ? roots : [document.body]) {
            let walker = document.createTreeWalker(root, NodeFilter.SHOW_TEXT)
            let last_block = null
            while (walker.nextNode()) {
                let node = walker.currentNode
                let parent = node.parentElement
                if (parent.closest(IGNORED)
                    || !parent.getClientRects().length && !parent.closest(COLLAPSED)) {
                    continue
                }
                let current_block = block(node)
                if (current_block !== last_block) {
                    add('\n', node, 0)
                    last_block = current_block
                }
                for (let i = 0; i < node.data.length; i++) {
                    if (/\s/.test(node.data[i])) {
                        if (!/\s/.test(chars[chars.length - 1])) {
                            add(' ', node, i)
                        }
                    } else {
                        for (let char of fold(node.data[i])) {
                            add(char, node, i)
                        }
                    }
                }
            }
        }
        result.text = chars.join('')
        return result
    }

    function search(text) {
        let result = []
        let position = text ? content.text.indexOf(text) : -1
        while (position !== -1) {
            result.push(position)
            position = content.text.indexOf(text, position + text.length)
        }
        return result
    }

    function range(position) {
        let last = position + query.length - 1
        let result = document.createRange()
        result.setStart(content.nodes[position], content.offsets[position])
        result.setEnd(content.nodes[last], content.offsets[last] + 1)
        return result
    }

    function expand(node) {
        // Expand all collapsed parts of the page containing given node.
        let widget = node.parentElement.closest(COLLAPSED)
        while (widget) {
            let control = widget.querySelector('[aria-expanded="false"]')
            let fx = window.jQuery ? window.jQuery.fx : {}
            let off = fx.off
            // Without the animation, so that the position is known at once.
            fx.off = true
            if (control) {
                control.click()
            }
            fx.off = off
            widget = widget.parentElement.closest(COLLAPSED)
        }
    }

    function select(selected) {
        let selection = window.getSelection()
        selection.removeAllRanges()
        selection.addRange(selected)
    }

    function show() {
        let found = range(matches[current])
        expand(found.startContainer)
        select(found)
        if (highlights) {
            highlights.set('pytis-find-current', new Highlight(found))
        }
        let rect = found.getBoundingClientRect()
        if (rect.top < 0 || rect.bottom > window.innerHeight) {
            window.scrollBy(0, rect.top - window.innerHeight / 3)
        }
    }

    function clear() {
        if (highlights) {
            highlights.delete('pytis-find')
            highlights.delete('pytis-find-current')
        }
    }

    function find(text, step) {
        // Find given text and return the number of the current match and the
        // number of all matches as a string, such as '3/12'.  When the text
        // is the same as in the last call, the current match moves by 'step'
        // (1, -1 or 0).  Otherwise it is the first match since the last one.
        content = content || read_content()
        text = fold(text).replace(/\s+/g, ' ').trim()
        if (text !== query) {
            let position = current === -1 ? 0 : matches[current]
            query = text
            matches = search(text)
            current = matches.length ? Math.max(matches.findIndex(x => x >= position), 0) : -1
        } else if (matches.length) {
            current = (current + step + matches.length) % matches.length
        }
        clear()
        if (matches.length) {
            if (highlights) {
                highlights.set('pytis-find', new Highlight(...matches.map(range)))
            }
            show()
        } else {
            window.getSelection().removeAllRanges()
        }
        return (current + 1) + '/' + matches.length
    }

    function close() {
        // Remove the highlighting and move the focus to the current match, so
        // that a screen reader continues reading from there.
        clear()
        if (current !== -1) {
            let found = range(matches[current])
            let element = block(found.startContainer)
            if (!element.hasAttribute('tabindex')) {
                element.setAttribute('tabindex', '-1')
                element.style.outline = 'none'
            }
            element.focus({preventScroll: true})
            select(found)
        }
    }

    if (highlights) {
        let style = document.createElement('style')
        style.textContent = '::highlight(pytis-find) { background-color: #ffe99a; color: #000; }'
            + '::highlight(pytis-find-current) { background-color: #ff9d3c; color: #000; }'
        document.head.appendChild(style)
        // The current match is displayed above the other matches.
        highlights.set('pytis-find', new Highlight())
        clear()
    }

    // The embedded browser doesn't pass key presses to wx on some platforms
    // (macOS), so the shortcuts are sent to the application from here.
    document.addEventListener('keydown', function (event) {
        let command = null
        if (event.key === 'F3') {
            command = event.shiftKey ? 'previous' : 'next'
        } else if (event.key === 'Escape') {
            command = 'close'
        } else if ((event.ctrlKey || event.metaKey) && !event.altKey
                   && event.key.toLowerCase() === 'f') {
            command = event.shiftKey ? 'search' : 'find'
        } else if ((event.ctrlKey || event.metaKey) && !event.altKey && !event.shiftKey
                   && event.key.toLowerCase() === 'l') {
            command = 'location'
        }
        // Defined by 'wx.html2.WebView.AddScriptMessageHandler()'.
        if (command && window.pytis_find_command) {
            window.pytis_find_command.postMessage(command)
            if (command !== 'close') {
                event.preventDefault()
            }
        }
    })

    return {find: find, close: close}
})()
