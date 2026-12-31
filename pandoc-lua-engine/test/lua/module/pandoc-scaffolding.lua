local tasty = require 'tasty'

local test = tasty.test_case
local assert = tasty.assert

return {
  test('render lists before calling the writer (#10817)', function ()
    local writer = pandoc.scaffolding.Writer
    writer.Inline.Str = function (str) return str.text end
    writer.Block.Para = function (para) return writer.Inlines(para.content) end

    local blocks = {pandoc.Para 'one', pandoc.Para 'two'}
    assert.are_equal('one\n\ntwo', writer.Blocks(blocks):render())
    local doc = pandoc.Pandoc(blocks)
    assert.are_equal('one\n\ntwo', writer.Pandoc(doc):render())
  end),
}
