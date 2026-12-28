{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The chat page draws an agent's reply from markdown in the browser. These
tests run that script ('markdownSource') under node, with a stand-in for the
few DOM calls it makes, and compare what it builds as HTML.

Without node on the PATH the tests say so and pass: the page itself is still
checked by the chat-page test.
-}
module MarkdownTests (markdownTests) where

import qualified Data.Aeson as Aeson
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as LByteString
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import System.Directory (findExecutable)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.IO.Temp (withSystemTempDirectory)
import System.Process (readProcessWithExitCode)
import Test.Tasty
import Test.Tasty.HUnit

import AgentsServer.UI (markdownSource, uiPage)

markdownTests :: TestTree
markdownTests =
    testGroup
        "chat page markdown"
        [ testCase "replies render as markdown, and only as safe markup" renderTest
        , testCase "the renderer never sets innerHTML" $
            assertBool "no innerHTML in the renderer" (not ("innerHTML" `Text.isInfixOf` markdownSource))
        , testCase "the page's script parses" scriptParsesTest
        , testCase "a tool's images are drawn, nothing else it answers with" toolImagesTest
        ]

{- | Which parts of tool results the page draws, and what it calls a failed
call: its own functions, cut out of the script, under node.
-}
toolImagesTest :: Assertion
toolImagesTest =
    findExecutable "node" >>= \case
        Nothing -> hPutStrLn stderr "node is not on the PATH: the images of tool results not checked"
        Just node -> withSystemTempDirectory "images" $ \dir -> do
            let script = dir </> "images.js"
                between from to = fst (Text.breakOn to (snd (Text.breakOn from uiPage)))
                media mime = "{type: 'media', mimeType: '" <> mime <> "', base64Data: 'AAAA'}"
                mixed parts = "{result: {type: 'mixed', parts: [" <> Text.intercalate ", " parts <> "]}}"
            ByteString.writeFile script . Text.encodeUtf8 $
                Text.unlines
                    [ between "function presentedParts(" "function base64Blob("
                    , between "function isError(" "function sizeLabel("
                    , "const outcomes = ["
                        <> Text.intercalate
                            ", "
                            [ "null"
                            , mixed ["{type: 'text', text: 'see'}", media "image/png", media "image/svg+xml", media "text/html", media "image/jpeg"]
                            , "{result: " <> media "image/gif" <> "}"
                            , mixed ["{type: 'presented', mimeType: 'image/svg+xml', filename: 'a.svg'}"]
                            ]
                        <> "];"
                    , "const failed = " <> mixed ["{type: 'text', text: '{\"isError\":true}\\nno'}", media "image/png"] <> ";"
                    , "process.stdout.write(JSON.stringify([presentedParts(outcomes).map(p => p.filename), isError(failed), isError(outcomes[1])]));"
                    ]
            (code, out, err) <- readProcessWithExitCode node [script] ""
            assertEqual ("node ran the page's functions: " <> err) ExitSuccess code
            out @?= "[[\"image-1.png\",\"image-2.jpeg\",\"image-1.gif\",\"a.svg\"],true,false]"

{- | The page's script, all its parts together, is valid JavaScript: a name
declared twice at the top level (two parts each declaring it) is a
SyntaxError that stops the whole page, which only a parse catches.
-}
scriptParsesTest :: Assertion
scriptParsesTest =
    findExecutable "node" >>= \case
        Nothing -> hPutStrLn stderr "node is not on the PATH: the page's script not checked"
        Just node -> withSystemTempDirectory "page" $ \dir -> do
            let script = dir </> "page.js"
                (_, afterOpen) = Text.breakOn "<script>" uiPage
                body = fst (Text.breakOn "</script>" (Text.drop (Text.length "<script>") afterOpen))
            assertBool "the page has a script" (not (Text.null body))
            ByteString.writeFile script (Text.encodeUtf8 body)
            (code, _, err) <- readProcessWithExitCode node ["--check", script] ""
            assertEqual ("node parses the page's script: " <> err) ExitSuccess code

renderTest :: Assertion
renderTest =
    findExecutable "node" >>= \case
        Nothing -> hPutStrLn stderr "node is not on the PATH: markdown rendering not checked"
        Just node -> withSystemTempDirectory "markdown" $ \dir -> do
            let script = dir </> "render.js"
                inputs = Text.decodeUtf8 (LByteString.toStrict (Aeson.encode [input | (_, input, _) <- cases]))
            ByteString.writeFile script . Text.encodeUtf8 $
                Text.unlines
                    [ domStandIn
                    , markdownSource
                    , "const out = " <> inputs <> ".map(t => markdown(t).html);"
                    , "process.stdout.write(JSON.stringify(out));"
                    ]
            (code, out, err) <- readProcessWithExitCode node [script] ""
            assertEqual ("node ran the renderer: " <> err) ExitSuccess code
            case Aeson.decode (LByteString.fromStrict (Text.encodeUtf8 (Text.pack out))) of
                Nothing -> assertFailure ("not a JSON list of strings: " <> out)
                Just htmls -> do
                    length htmls @?= length cases
                    sequence_
                        [ assertEqual (Text.unpack name <> "\n  from " <> show input) expected html
                        | ((name, input, expected), html) <- zip cases (htmls :: [Text])
                        ]

{- | Just enough of the DOM for the renderer: elements, text and fragments,
serialized as HTML with attributes sorted. Text is escaped on the way out,
which is what a browser does with a text node.
-}
domStandIn :: Text
domStandIn =
    Text.unlines
        [ "const esc = s => s.replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/>/g, '&gt;').replace(/\"/g, '&quot;');"
        , "class MdNode {"
        , "  constructor() { this.childNodes = []; }"
        , "  appendChild(c) {"
        , "    if (c instanceof MdFragment) { this.childNodes.push(...c.childNodes); c.childNodes = []; }"
        , "    else this.childNodes.push(c);"
        , "    return c;"
        , "  }"
        , "  append(...cs) { cs.forEach(c => this.appendChild(c)); }"
        , "  get html() { return this.childNodes.map(c => c.html).join(''); }"
        , "}"
        , "class MdFragment extends MdNode {}"
        , "class MdText { constructor(t) { this.data = String(t); } get html() { return esc(this.data); } }"
        , "class MdElement extends MdNode {"
        , "  constructor(tag) { super(); this.tag = tag; this.attrs = {}; this.style = {}; this.className = ''; }"
        , "  setAttribute(k, v) { this.attrs[k] = String(v); }"
        , "  set textContent(t) { this.childNodes = [new MdText(t)]; }"
        , "  set innerHTML(_) { throw new Error('innerHTML'); }"
        , "  get html() {"
        , "    const a = Object.assign({}, this.className ? {class: this.className} : {}, this.style.textAlign ? {style: 'text-align:' + this.style.textAlign} : {}, this.attrs);"
        , "    const attrs = Object.keys(a).sort().map(k => ' ' + k + '=\"' + esc(a[k]) + '\"').join('');"
        , "    return '<' + this.tag + attrs + '>' + (this.tag === 'hr' ? '' : super.html + '</' + this.tag + '>');"
        , "  }"
        , "}"
        , "const document = {"
        , "  createElement: t => new MdElement(t),"
        , "  createTextNode: t => new MdText(t),"
        , "  createDocumentFragment: () => new MdFragment(),"
        , "};"
        ]

-- | (what it checks, the reply, the HTML it draws)
cases :: [(Text, Text, Text)]
cases =
    [ ( "headings, closing hashes dropped, #tag is text"
      , "# Title\n## Sub ##\n###### six\n#tag"
      , "<h1>Title</h1><h2>Sub</h2><h6>six</h6><div class=\"md-text\">#tag</div>"
      )
    , ( "a bullet list with a nested list"
      , "- a\n- b\n  - c\n  - d\n- e"
      , "<ul><li><div class=\"md-text\">a</div></li><li><div class=\"md-text\">b</div><ul><li><div class=\"md-text\">c</div></li><li><div class=\"md-text\">d</div></li></ul></li><li><div class=\"md-text\">e</div></li></ul>"
      )
    , ( "an ordered list, nested, loose, a sibling after a blank line"
      , "1. one\n2. two\n   1. sub\n\n3. three"
      , "<ol><li><div class=\"md-text\">one</div></li><li><div class=\"md-text\">two</div><ol><li><div class=\"md-text\">sub</div></li></ol></li><li><div class=\"md-text\">three</div></li></ol>"
      )
    , ( "an ordered list keeps its first number"
      , "5. five\n6. six"
      , "<ol start=\"5\"><li><div class=\"md-text\">five</div></li><li><div class=\"md-text\">six</div></li></ol>"
      )
    , ( "a list ends at a paragraph after a blank line"
      , "Intro:\n* x\n+ y\n\nafter"
      , "<div class=\"md-text\">Intro:</div><ul><li><div class=\"md-text\">x</div></li><li><div class=\"md-text\">y</div></li></ul><div class=\"md-text\">after</div>"
      )
    , ( "a bullet and a numbered list are two lists"
      , "- a\n1. b"
      , "<ul><li><div class=\"md-text\">a</div></li></ul><ol><li><div class=\"md-text\">b</div></li></ol>"
      )
    , ( "a list item holds a code block"
      , "1. step\n   ```sh\n   echo <hi>\n   ```\n2. next"
      , "<ol><li><div class=\"md-text\">step</div><pre><code>echo &lt;hi&gt;</code></pre></li><li><div class=\"md-text\">next</div></li></ol>"
      )
    , ( "a blockquote with a lazy line, and one nested"
      , "> quote **b**\n> more\nlazy\n\n> > nested"
      , "<blockquote><div class=\"md-text\">quote <strong>b</strong>\nmore\nlazy</div></blockquote><blockquote><blockquote><div class=\"md-text\">nested</div></blockquote></blockquote>"
      )
    , ( "horizontal rules"
      , "a\n\n---\n***\n_ _ _"
      , "<div class=\"md-text\">a</div><hr><hr><hr>"
      )
    , ( "italics, bold, and snake_case left alone"
      , "a *it* _it_ snake_case_name **b *i* b** __u__"
      , "<div class=\"md-text\">a <em>it</em> <em>it</em> snake_case_name <strong>b <em>i</em> b</strong> <strong>u</strong></div>"
      )
    , ( "links open in a new tab, without an opener"
      , "[ok](https://e.com/a_(b)) <https://x.y> see https://a.b/c_d. end"
      , "<div class=\"md-text\"><a href=\"https://e.com/a_(b)\" rel=\"noopener noreferrer\" target=\"_blank\">ok</a> <a href=\"https://x.y\" rel=\"noopener noreferrer\" target=\"_blank\">https://x.y</a> see <a href=\"https://a.b/c_d\" rel=\"noopener noreferrer\" target=\"_blank\">https://a.b/c_d</a>. end</div>"
      )
    , ( "a link's text is drawn as markdown, the title dropped"
      , "[link **bold**](https://a.b \"title\") [m](mailto:a@b.c)"
      , "<div class=\"md-text\"><a href=\"https://a.b\" rel=\"noopener noreferrer\" target=\"_blank\">link <strong>bold</strong></a> <a href=\"mailto:a@b.c\" rel=\"noopener noreferrer\" target=\"_blank\">m</a></div>"
      )
    , ( "javascript:, data: and relative links are text"
      , "[bad](javascript:alert(1)) [d](data:text/html,<b>x</b>) [r](/relative)"
      , "<div class=\"md-text\">bad d r</div>"
      )
    , ( "HTML in a reply is text"
      , "<img src=x onerror=alert(1)> & <script>x</script>"
      , "<div class=\"md-text\">&lt;img src=x onerror=alert(1)&gt; &amp; &lt;script&gt;x&lt;/script&gt;</div>"
      )
    , ( "HTML in a code block and in a table is text"
      , "```\n<b>x</b>\n```\n| <i> | b |\n|---|--:|\n| *x* | `<y>` |"
      , "<pre><code>&lt;b&gt;x&lt;/b&gt;</code></pre><div class=\"md-table\"><table><thead><tr><th>&lt;i&gt;</th><th style=\"text-align:right\">b</th></tr></thead><tbody><tr><td><em>x</em></td><td style=\"text-align:right\"><code>&lt;y&gt;</code></td></tr></tbody></table></div>"
      )
    , ( "HTML in a link target is not markup"
      , "[x](https://a.b/\"><script>)"
      , "<div class=\"md-text\"><a href=\"https://a.b/&quot;&gt;&lt;script&gt;\" rel=\"noopener noreferrer\" target=\"_blank\">x</a></div>"
      )
    , ( "what only looks like a list stays text"
      , "-not a list\n1.\n2024 was a year"
      , "<div class=\"md-text\">-not a list\n1.\n2024 was a year</div>"
      )
    , ( "deep nesting ends in text"
      , ">>>>>>>>>>>>>>>>>>>> deep"
      , "<blockquote><blockquote><blockquote><blockquote><blockquote><blockquote><blockquote><blockquote><blockquote><blockquote><blockquote><blockquote><blockquote><div class=\"md-text\">&gt;&gt;&gt;&gt;&gt;&gt;&gt; deep</div></blockquote></blockquote></blockquote></blockquote></blockquote></blockquote></blockquote></blockquote></blockquote></blockquote></blockquote></blockquote></blockquote>"
      )
    ]
