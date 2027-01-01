package org.podval.xml

/** Construction DSL for [[Xml]]. Inspired by ZIO Blocks HTML.
  *
  * `import org.podval.xml.dsl.{*, given}` (or `Xml.div`) builds the same tree
  * as parsed markup. The operators follow ZIO Blocks HTML (`:=` / `+=`,
  * `ToModifier` flattening, `.when`, `inlineJs` / `externalJs`):
  *
  * {{{
  * div(className := "toc", h3("Table of Contents"), ul(items))
  * script(typeAttr := "module").inlineJs(code)
  *
  * A `given XmlNs` in scope binds names created by `element(name, mods*)` and the tag helpers.
  * `Xml.element(name)` with no mods stays URI-less.
  * `xmlns := uri` on a call replaces that given for the names created by the same call.
  * `xmlns := ""` clears that call's default binding.
  *
  * given XmlNs = XmlNs(Some(ns))
  * element("urlset", element("url", element("loc", href)))
  * }}}
  *
  * This DSL builds `Xml.Element`. Another AST is `element.to[TO]`.
  * Coordinates and `import …given` stay in Adapter dependencies.
  * `set` and `:=` store an empty string as the attribute value, including
  * `alt=""`. `xmlns := uri` is construction-context sugar and does not store
  * an attribute. `set(attribute, None)` and `setId(None)` leave
  * the current value unchanged. `remove` drops the attribute.
  * A Boolean `:= false` omits the attribute; `:= true` writes `"true"`.
  * Owned nodes are well-formed at construction (see [[XmlNode.Element]]).
  * `Xml.comment` and `Xml.processingInstruction` still return `Option`:
  * `None` means an HTML adapter cannot represent that node.
  */
object dsl extends XmlNsLowPriority:
  given xml: Xml.type = Xml

  export Xml.{
    XmlMod,
    ToXmlMod,
    Attr,
    MultiAttr,
    element,
    a,
    abbr,
    area,
    article,
    aside,
    audio,
    b,
    base,
    bdi,
    bdo,
    blockquote,
    body,
    br,
    button,
    cite,
    code,
    col,
    data,
    dd,
    del,
    details,
    dfn,
    div,
    dl,
    dt,
    em,
    embed,
    figcaption,
    figure,
    footer,
    h1,
    h2,
    h3,
    head,
    header,
    hr,
    html,
    i,
    iframe,
    img,
    input,
    kbd,
    label,
    li,
    link,
    main,
    mark,
    meta,
    nav,
    noscript,
    `object`,
    ol,
    option,
    p,
    picture,
    pre,
    q,
    s,
    samp,
    script,
    small,
    source,
    span,
    strong,
    style,
    sub,
    summary,
    sup,
    table,
    td,
    th,
    time,
    title,
    tr,
    track,
    u,
    ul,
    `var`,
    video,
    wbr,
    className,
    id,
    href,
    src,
    rel,
    titleAttr,
    contentAttr,
    langAttr,
    `type`,
    typeAttr,
    `for`,
    forAttr,
    target,
    role,
    name,
    charset,
    httpEquiv,
    itemProp,
    itemType,
    itemScope,
    hidden,
    datetime,
    xmlns,
    aria,
    attr
  }
  export XmlNode.{flatMapNodes, convertElements}
  export Xml.ToXmlMod.given
