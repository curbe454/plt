let blocks = [...document.querySelector('#content #right').children]
// [...document.querySelector('.sourceCode code').children]

let titleMapping = (e) => {
    let text = e.textContent
    switch (e.tagName) {
    case 'H1': return text + '\n' + '='.repeat(text.length); break
    case 'H2': return text + '\n' + '-'.repeat(text.length); break
    default: return text
    }
}

let textMapping = (para) => {
    return [...para.childNodes].map(n => {
        switch (n.nodeName) {
        case 'EM':     return '*' + n.textContent + '*'
        case 'STRONG': return '**' + n.textContent + '**'
        case 'CODE':   return '`' + n.textContent + '`'
        // case '#text':  return n.textContent
        case 'A':      return `[${n.textContent}](${n.href})`
        default:       return n.textContent
        }
    }).join('')
}

let preMapping = (e) =>
    e.textContent.split('\n').map(s => ' '.repeat(4) + s).join('\n')

let plainCodeMapping = (block) => {
    return [...block.querySelector('code').children]
        .map(s => ' '.repeat(4) + s.textContent)
        .join('\n')
}

let isTitle     = (e) => /^H[1-6]$/.test(e.tagName)
let isText      = (e) => e.tagName === 'P'
let isPre       = (e) => e.tagName === 'PRE'
let isBirdCode  = (e) => e.matches('div.sourceCode') && e.querySelector('pre.literatehaskell')
let isPlainCode = (e) => e.matches('div.sourceCode') && !e.querySelector('pre.literatehaskell')

let lhs = blocks
    .map(e => {
        if      (isTitle(e))     return titleMapping(e)
        else if (isText(e))      return textMapping(e)
        else if (isPre(e))       return preMapping(e)
        else if (isBirdCode(e))  return e.textContent
        else if (isPlainCode(e)) return plainCodeMapping(e)
        else return e.textContent
    })
    .filter(e => typeof e === 'string')
    .map(text => text + '\n')
    .join('\n')

console.log(lhs)
