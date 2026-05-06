namespace DaoFP

module Parser =
    open FParsec
    open AST

    let private ws = spaces

    let private kw s = pstring s .>> ws

    // Идентификаторы: буквы, цифры, _, ?, !
    let private pIdent : Parser<string, unit> =
        let isIdStart c = isLetter c || c = '_'
        let isIdContinue c = isLetter c || isDigit c || c = '_' || c = '?' || c = '!'
        identifier (IdentifierOptions(
            isAsciiIdStart = isIdStart,
            isAsciiIdContinue = isIdContinue
        )) .>> ws

    // Целые числа (могут быть отрицательными)
    let private pInteger : Parser<Expr, unit> =
        let dash = kw "-"
        let num = pint32 .>> ws
        (attempt (dash >>. num |>> fun n -> Integer (-n))) <|> (num |>> Integer)

    // Булевы значения
    let private pBoolean : Parser<Expr, unit> =
        choice [
            kw "陽" >>% Boolean true
            kw "陰" >>% Boolean false
            kw "true" >>% Boolean true
            kw "false" >>% Boolean false
            kw "真" >>% Boolean true
            kw "偽" >>% Boolean false
        ]

    // Строки
    let private pString : Parser<Expr, unit> =
        let normalStr =
            between (pstring "\"") (pstring "\"")
                (manySatisfy (fun c -> c <> '"'))
            |>> String
        let jpStr =
            between (pstring "「") (pstring "」")
                (manySatisfy (fun c -> c <> '」'))
            |>> String
        (jpStr <|> normalStr) .>> ws

    // 8 триграмм
    let private pTrigram : Parser<Expr, unit> =
        choice [
            kw "☰" >>% Primitive Qian
            kw "乾" >>% Primitive Qian
            kw "天" >>% Primitive Qian
            kw "Qian" >>% Primitive Qian
            kw "S" >>% Primitive Qian

            kw "☷" >>% Primitive Kun
            kw "坤" >>% Primitive Kun
            kw "地" >>% Primitive Kun
            kw "Kun" >>% Primitive Kun
            kw "K" >>% Primitive Kun

            kw "☳" >>% Primitive Zhen
            kw "震" >>% Primitive Zhen
            kw "雷" >>% Primitive Zhen
            kw "Zhen" >>% Primitive Zhen
            kw "I" >>% Primitive Zhen

            kw "☴" >>% Primitive Xun
            kw "巽" >>% Primitive Xun
            kw "風" >>% Primitive Xun
            kw "Xun" >>% Primitive Xun
            kw "B" >>% Primitive Xun

            kw "☵" >>% Primitive Kan
            kw "坎" >>% Primitive Kan
            kw "水" >>% Primitive Kan
            kw "Kan" >>% Primitive Kan
            kw "C" >>% Primitive Kan

            kw "☲" >>% Primitive Li
            kw "離" >>% Primitive Li
            kw "火" >>% Primitive Li
            kw "Li" >>% Primitive Li
            kw "W" >>% Primitive Li

            kw "☶" >>% Primitive Gen
            kw "艮" >>% Primitive Gen
            kw "山" >>% Primitive Gen
            kw "Gen" >>% Primitive Gen
            kw "Y" >>% Primitive Gen

            kw "☱" >>% Primitive Dui
            kw "兌" >>% Primitive Dui
            kw "澤" >>% Primitive Dui
            kw "Dui" >>% Primitive Dui
        ]

    // 5 мудрецов
    let private pSage : Parser<Expr, unit> =
        choice [
            kw "伏羲" >>% SageArt FuXi
            kw "FuXi" >>% SageArt FuXi
            kw "+" >>% SageArt FuXi
            kw "-" >>% SageArt FuXi

            kw "女媧" >>% SageArt NuWa
            kw "NuWa" >>% SageArt NuWa
            kw "*" >>% SageArt NuWa
            kw "/" >>% SageArt NuWa

            kw "神農" >>% SageArt ShenNong
            kw "ShenNong" >>% SageArt ShenNong
            kw "=" >>% SageArt ShenNong
            kw "<" >>% SageArt ShenNong
            kw ">" >>% SageArt ShenNong

            kw "黃帝" >>% SageArt HuangDi
            kw "HuangDi" >>% SageArt HuangDi
            kw "&" >>% SageArt HuangDi
            kw "|" >>% SageArt HuangDi
            kw "!" >>% SageArt HuangDi

            kw "老子" >>% SageArt LaoZi
            kw "LaoZi" >>% SageArt LaoZi
            kw "print" >>% SageArt LaoZi
        ]

    // Символ (переменная)
    let private pSymbol : Parser<Expr, unit> =
        pIdent |>> Symbol

    // Void (пустота)
    let private pVoid : Parser<Expr, unit> =
        choice [
            kw "虛" >>% Void
            kw "nil" >>% Void
            kw "()" >>% Void
        ]

    // Основное выражение (forward declaration)
    let private pExpr, pExprRef = createParserForwardedToRef<Expr, unit>()

    // Атомарное выражение
    let private pAtom =
        choice [
            attempt pInteger
            attempt pBoolean
            attempt pString
            attempt pTrigram
            attempt pSage
            attempt pVoid
            pSymbol
        ]

    // Список-дракон: [e1 e2 e3]
    let private pDragonScroll : Parser<Expr, unit> =
        between (pstring "[" .>> ws) (pstring "]" .>> ws) (many pExpr)
        |>> DragonScroll

    // Гармония: ⟨e1 e2 e3⟩ или (e1 e2 e3)
    let private pHarmony : Parser<Expr, unit> =
        let jpHarmony =
            between (pstring "⟨" .>> ws) (pstring "⟩" .>> ws) (many pExpr)
            |>> Harmony
        let parenHarmony =
            between (pstring "(" .>> ws) (pstring ")" .>> ws) (many pExpr)
            |>> function
                | [] -> Void
                | [e] -> e
                | es -> Harmony es
        jpHarmony <|> parenHarmony

    // Инь-Ян (if): ☯ условие ? тогда : иначе
    let private pYinYang : Parser<Expr, unit> =
        kw "☯" >>. between (pstring "(" .>> ws) (pstring ")" .>> ws)
            (pipe3
                (pExpr .>> kw "?")
                (pExpr .>> kw ":")
                pExpr
                (fun c t e -> YinYang(c, t, e)))

    // Наречение имени (let): 道 x = значение 德 тело
    let private pNaming : Parser<Expr, unit> =
        kw "道" >>. pipe3
            (pIdent .>> kw "=")
            (pExpr .>> kw "德")
            pExpr
            (fun x e1 e2 -> Naming(x, e1, e2))

    // Вечное имя (letrec): 常道 f = значение 常德 тело
    let private pEternalNaming : Parser<Expr, unit> =
        kw "常道" >>. pipe3
            (pIdent .>> kw "=")
            (pExpr .>> kw "常德")
            pExpr
            (fun x e1 e2 -> EternalNaming(x, e1, e2))

    // Поток ци (применение функций через пробел)
    let private pFlow : Parser<Expr, unit> =
        let term = choice [
            attempt pDragonScroll
            attempt pYinYang
            attempt pHarmony
            attempt pNaming
            attempt pEternalNaming
            pAtom
        ]
        many1 term |>> function
            | [single] -> single
            | f :: args -> List.fold (fun acc arg -> Flow(acc, arg)) f args
            | [] -> Void

    do pExprRef := pFlow

    // Парсинг всей программы
    let parseProgram code =
        match run (ws >>. many pExpr .>> eof) code with
        | Success(exprs, _, _) -> Result.Ok exprs
        | Failure(msg, _, _) -> Result.Error msg

    // Парсинг одного выражения
    let parseOne code =
        match run (ws >>. pExpr .>> eof) code with
        | Success(expr, _, _) -> Result.Ok expr
        | Failure(msg, _, _) -> Result.Error msg
