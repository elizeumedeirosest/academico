-- Filtro Lua: injeta campos do YAML como <meta> tags no <head>
-- Isso garante que tipo-documento fique disponível via
-- document.querySelector('meta[name="tipo-documento"]')

function Meta(meta)
  local tipo = meta['tipo-documento']
  if tipo then
    local valor = pandoc.utils.stringify(tipo)
    local tag = string.format('<meta name="tipo-documento" content="%s">', valor)
    meta['header-includes'] = meta['header-includes'] or pandoc.MetaList({})
    table.insert(meta['header-includes'], pandoc.MetaBlocks({
      pandoc.RawBlock('html', tag)
    }))
  end
  return meta
end
