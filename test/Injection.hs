-- | untrusted identifiers must stay inside their own line, inert.
module Injection (tests) where

import Data.Text (Text)
import Data.Text qualified as T
import DdlToErd (ddlToMermaid)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

tests :: TestTree
tests =
    testGroup
        "injection"
        [ renders
            "newline + init directive in a name"
            "create table `a\n%%{init: {\"securityLevel\":\"loose\"}}%%` (id int);"
            ["    \"ainit: securityLevel:loose\" {", "        int id", "    }"]
        , renders
            "html in a name"
            "create table `<img src=x onerror=alert(1)>` ();"
            ["    \"img src=x onerror=alert(1)\""]
        , renders
            "newline + directive + html in an fk label"
            "create table p (id int);\n\
            \create table c (`x\n%%{init: {}}%%<b>y</b>` int references p);"
            [ "    p {"
            , "        int id"
            , "    }"
            , "    c {"
            , "        int x____init________b_y__b_ FK"
            , "    }"
            , "    p |o--o{ c : \"xinit: by/b\""
            ]
        , renders
            "mermaid entities and quotes"
            "create table [#lt;b#gt; &lt;i&gt; \"q\" `t` {x}] ();"
            ["    \"#ltb#gt &lti&gt q t x\""]
        , renders
            "direction statement in a name"
            "create table \"x direction LR\" ();"
            ["    \"x direction_LR\""]
        , renders
            "column-less name ending in direction"
            "create table x_direction (); create table tbl ();"
            ["    \"x_direction\"", "    tbl"]
        , renders "empty name" "create table \"\" ();" ["    _"]
        , renders
            "overlong name"
            ("create table " <> T.replicate 200 "n" <> " ();")
            ["    " <> T.replicate 128 "n"]
        , renders
            "mermaid keyword as a name"
            "create table class (id int);"
            ["    \"class\" {", "        int id", "    }"]
        , renders
            "key markers as column name or type"
            "create table t (pk int, x fk, y uk(3), pk_ok int);"
            ["    t {", "        int pk_", "        fk_ x", "        uk_(3) y", "        int pk_ok", "    }"]
        , renders
            "4-byte chars cut at 128 bytes, on a char boundary"
            ("create table \"a" <> T.replicate 40 "\x1D54F" <> "\" ();")
            ["    \"a" <> T.replicate 31 "\x1D54F" <> "\""]
        , renders
            "katex delimiters in a name and fk label"
            "create table \"$$#$$\" (id int);\n\
            \create table c (`$$x$$` int references \"$$#$$\");"
            [ "    \"#\" {"
            , "        int id"
            , "    }"
            , "    c {"
            , "        int __x__ FK"
            , "    }"
            , "    \"#\" |o--o{ c : \"x\""
            ]
        , renders "blank name" "create table \" \" (id int);" ["    _ {", "        int id", "    }"]
        , renders
            "blank parent"
            "create table c (x int references \" \");"
            ["    c {", "        int x FK", "    }", "    _ |o--o{ c : \"x\""]
        , renders
            "blank after the cut"
            ("create table \"" <> T.replicate 130 " " <> "y\" ();")
            ["    _"]
        , renders
            "mermaid entity and generic escapes"
            "create table p (id int);\n\
            \create table \"\xFB02\xB0lt\xB6\xDFimg src=x\xFB02\xB0\xB0\&10\xB6\xDF~T~\" (\
            \`\xFB02\xB0\xB0\&10\xB6\xDF~T~` int references p);"
            [ "    p {"
            , "        int id"
            , "    }"
            , "    \"\xB0lt\xDFimg src=x\xB0\xB0\&10\xDFT\" {"
            , "        int ___10___T_ FK"
            , "    }"
            , "    p |o--o{ \"\xB0lt\xDFimg src=x\xB0\xB0\&10\xDFT\" : \"\xB0\xB0\&10\xDFT\""
            ]
        , renders
            "names that scrub or cut alike"
            ( "create table \"a%b\" (id int); create table ab (id int); create table ab_2 ();\n\
              \create table c (x int references \"a%b\", y int references ab,\n\
              \    z int references \"a{b}\");\n\
              \create table "
                <> T.replicate 130 "n"
                <> " (); create table "
                <> T.replicate 129 "n"
                <> " ();"
            )
            [ "    ab {"
            , "        int id"
            , "    }"
            , "    ab_3 {"
            , "        int id"
            , "    }"
            , "    ab_2"
            , "    c {"
            , "        int x FK"
            , "        int y FK"
            , "        int z FK"
            , "    }"
            , "    " <> T.replicate 128 "n"
            , "    " <> T.replicate 128 "n" <> "_2"
            , "    ab |o--o{ c : \"x\""
            , "    ab_3 |o--o{ c : \"y\""
            , "    ab_4 |o--o{ c : \"z\""
            ]
        ]

renders :: String -> Text -> [Text] -> TestTree
renders name sql body = testCase name $ T.lines (ddlToMermaid sql) @?= "erDiagram" : body
