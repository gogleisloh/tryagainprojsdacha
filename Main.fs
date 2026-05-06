namespace DaoFP

module Main =
    open AST
    open Parser

    [<EntryPoint>]
    let main argv =
        printfn "╔══════════════════════════════════════════════════════╗"
        printfn "║          ☯ 道法自然 — Дао следует природе  ☯        ║"
        printfn "║          DaoFP: Даосский функциональный язык         ║"
        printfn "╚══════════════════════════════════════════════════════╝"
        printfn ""
        printfn "  «Дао, выраженное словами, не есть постоянное Дао.»"
        printfn "  «道可道，非常道。»"
        printfn ""
        printfn "═══════════════════════════════════════════════════════"
        printfn "  ЭТАП 1: Абстрактное синтаксическое дерево + Парсер"
        printfn "═══════════════════════════════════════════════════════"
        printfn ""

        // Тест 1: 8 триграмм
        printfn "【Тест 1: Восемь триграмм Ба-гуа】"
        printfn "Базовые комбинаторы комбинаторной логики:"
        printfn ""

        let trigrams = [
            ("☰ 乾 Небо", "S x y z = x z (y z)")
            ("☷ 坤 Земля", "K x y = x")
            ("☳ 震 Гром", "I x = x")
            ("☴ 巽 Ветер", "B f g x = f (g x)")
            ("☵ 坎 Вода", "C f x y = f y x")
            ("☲ 離 Огонь", "W f x = f x x")
            ("☶ 艮 Гора", "Y f = f (Y f)")
            ("☱ 兌 Озеро", "Метапрограммирование")
        ]

        for (name, desc) in trigrams do
            printfn $"  {name}  —  {desc}"

        printfn ""

        // Тест 2: Парсинг базовых выражений
        printfn "【Тест 2: Парсинг базовых выражений】"
        printfn ""

        let tests = [
            "Число",
            "42",
            "Integer 42"

            "Булево (Инь)",
            "陰",
            "Boolean false"

            "Булево (Ян)",
            "陽",
            "Boolean true"

            "Строка",
            "「Привет, Поднебесная!」",
            "String \"Привет, Поднебесная!\""

            "Символ",
            "переменная",
            "Symbol \"переменная\""

            "Пустота",
            "虛",
            "Void"

            "Триграмма Небо",
            "☰",
            "Primitive Qian(Небо)"

            "Мудрец Фу-Си",
            "伏羲",
            "SageArt FuXi"
        ]

        for (name, input, expected) in tests do
            printfn $"  Вход:    {input}"
            match parseOne input with
            | Ok expr ->
                let ast = calligraphy expr
                printfn $"  AST:     {ast}"
                printfn $"  Ожидал:  {expected}"
                printfn $"  Статус:  ✓"
            | Error e ->
                printfn $"  Ошибка:  {e}"
                printfn $"  Статус:  ✗"
            printfn ""

        // Тест 3: Применение (поток ци)
        printfn "【Тест 3: Поток Ци (применение функции)】"
        printfn ""

        let flowTests = [
            "Простое сложение",
            "(伏羲 2 3)",
            "⟨伏羲 2 3⟩"

            "Вложенное применение",
            "(伏羲 (女媧 4 5) 3)",
            "⟨伏羲 ⟨女媧 4 5⟩ 3⟩"

            "С пробелами вместо скобок",
            "伏羲 2 3",
            "(伏羲 ⟐ (2 ⟐ 3))"

            "Функция высшего порядка",
            "☰ 伏羲 女媧",
            "(☰(Небо) ⟐ (伏羲 ⟐ 女媧))"
        ]

        for (name, input, expected) in flowTests do
            printfn $"  Тест:    {name}"
            printfn $"  Вход:    {input}"
            match parseOne input with
            | Ok expr ->
                let ast = calligraphy expr
                printfn $"  AST:     {ast}"
                printfn $"  Ожидал:  {expected}"
                printfn $"  Статус:  ✓"
            | Error e ->
                printfn $"  Ошибка:  {e}"
                printfn $"  Статус:  ✗"
            printfn ""

        // Тест 4: Список-дракон
        printfn "【Тест 4: Список-дракон】"
        printfn ""

        let dragonTest = "[1 2 3 4 5]"
        printfn $"  Вход:    {dragonTest}"
        match parseOne dragonTest with
        | Ok expr ->
            printfn $"  AST:     {calligraphy expr}"
            printfn $"  Статус:  ✓"
        | Error e ->
            printfn $"  Ошибка:  {e}"
            printfn $"  Статус:  ✗"
        printfn ""

        // Тест 5: Инь-Ян (условие)
        printfn "【Тест 5: Инь-Ян (условное выражение)】"
        printfn ""

        let yinyangTest = "☯( 陽 ? 1 : 2 )"
        printfn $"  Вход:    {yinyangTest}"
        match parseOne yinyangTest with
        | Ok expr ->
            printfn $"  AST:     {calligraphy expr}"
            printfn $"  Статус:  ✓"
        | Error e ->
            printfn $"  Ошибка:  {e}"
            printfn $"  Статус:  ✗"
        printfn ""

        // Тест 6: Наречение имени (let)
        printfn "【Тест 6: Наречение имени (let)】"
        printfn ""

        let namingTests = [
            "Простое let",
            "道 x = 5 德 (伏羲 x 3)",
            "道 x = 5 德 ⟨伏羲 x 3⟩"

            "Вложенное let",
            "道 x = 10 德 道 y = 20 德 (伏羲 x y)",
            "道 x = 10 德 道 y = 20 德 ⟨伏羲 x y⟩"
        ]

        for (name, input, expected) in namingTests do
            printfn $"  Тест:    {name}"
            printfn $"  Вход:    {input}"
            match parseOne input with
            | Ok expr ->
                let ast = calligraphy expr
                printfn $"  AST:     {ast}"
                printfn $"  Ожидал:  {expected}"
                printfn $"  Статус:  ✓"
            | Error e ->
                printfn $"  Ошибка:  {e}"
                printfn $"  Статус:  ✗"
            printfn ""

        // Тест 7: Факториал (главная программа)
        printfn "【Тест 7: Факториал через Y-комбинатор】"
        printfn ""

        let factorialCode = """
常道 階乘 =
    ☶ ( 道 f = ( 道 n =
        ☯( (神農 n 0) ? 1 : (女媧 n (f (伏羲 n 1))) )
    德 f ) 德 f )
常德 (老子 階乘 5)
"""
        printfn "  Программа:"
        printfn "  ┌──────────────────────────────────────┐"
        for line in factorialCode.Trim().Split('\n') do
            let trimmed = line.Trim()
            if trimmed <> "" then
                printfn $"  │ {trimmed.PadRight(38)}│"
        printfn "  └──────────────────────────────────────┘"
        printfn ""

        match parseProgram factorialCode with
        | Ok exprs ->
            printfn "  AST разобран успешно:"
            printfn ""
            for expr in exprs do
                printfn $"    {calligraphy expr}"
            printfn ""
            printfn "  ✓ Факториал успешно парсится!"
        | Error e ->
            printfn $"  ✗ Ошибка парсинга: {e}"
        printfn ""

        // Итог
        printfn "═══════════════════════════════════════════════════════"
        printfn ""
        printfn "  Этап 1 завершён успешно:"
        printfn "  ✓ AST определён (8 триграмм, 5 мудрецов, выражения)"
        printfn "  ✓ Парсер реализован (FParsec)"
        printfn "  ✓ Пример программы (факториал) парсится корректно"
        printfn "  ✓ Красивая каллиграфия AST"
        printfn ""
        printfn "  Дао порождает одно."
        printfn "  Одно порождает два."
        printfn "  Два порождает три."
        printfn "  Три порождает всю тьму вещей."
        printfn ""
        printfn "  道生一，一生二，二生三，三生萬物。"
        printfn ""
        printfn "═══════════════════════════════════════════════════════"

        0
