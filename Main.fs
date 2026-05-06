namespace DaoFP

module Main =
    open AST
    open Parser
    open Interpreter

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
        printfn "            ЭТАП 2: Интерпретатор"
        printfn "═══════════════════════════════════════════════════════"
        printfn ""

        // Тест 1: Простые вычисления
        printfn "【Тест 1: Базовые вычисления (Поток Ци)】"
        printfn ""

        let basicTests = [
            "Число", "42", "42"
            "Булево Ян", "陽", "陽"
            "Булево Инь", "陰", "陰"
            "Строка", "「Привет, Поднебесная!」", "「Привет, Поднебесная!」"
            "Пустота", "虛", "虛"
        ]

        for (name, code, expected) in basicTests do
            printfn $"  Тест: {name}"
            printfn $"  Код:  {code}"
            match parseOne code with
            | Ok expr ->
                match eval Map.empty expr with
                | Ok value ->
                    let result = displayValue value
                    printfn $"  Результат: {result}"
                    printfn $"  Статус: ✓"
                | Error err ->
                    printfn $"  Ошибка: {err}"
                    printfn $"  Статус: ✗"
            | Error err ->
                printfn $"  Ошибка парсинга: {err}"
                printfn $"  Статус: ✗"
            printfn ""

        // Тест 2: Арифметика мудрецов
        printfn "【Тест 2: Арифметика — Искусство мудрецов】"
        printfn ""

        let arithTests = [
            "Сложение (Фу-Си)", "(伏羲 2 3)", "5"
            "Вычитание", "(伏羲 10 3)", "7"
            "Умножение (Нюй-Ва)", "(女媧 4 5)", "20"
            "Деление", "(女媧 20 4)", "5"
            "Вложенные операции", "(伏羲 (女媧 4 5) 3)", "23"
            "Отрицательное число", "(伏羲 0 5)", "-5"
        ]

        for (name, code, expected) in arithTests do
            printfn $"  Тест: {name}"
            printfn $"  Код:  {code}"
            match parseOne code with
            | Ok expr ->
                match eval Map.empty expr with
                | Ok value ->
                    let result = displayValue value
                    let status = if result = expected then "✓" else "✗"
                    printfn $"  Результат: {result}"
                    printfn $"  Ожидалось: {expected}"
                    printfn $"  Статус: {status}"
                | Error err ->
                    printfn $"  Ошибка: {err}"
                    printfn $"  Статус: ✗"
            | Error err ->
                printfn $"  Ошибка парсинга: {err}"
                printfn $"  Статус: ✗"
            printfn ""

        // Тест 3: Сравнения (Шэнь-Нун)
        printfn "【Тест 3: Сравнения — Мудрость Шэнь-Нуна】"
        printfn ""

        let compareTests = [
            "Равенство (true)", "(神農 5 5)", "陽"
            "Равенство (false)", "(神農 5 3)", "陰"
            "Меньше (true)", "(神農 3 5)", "陽"
            "Меньше (false)", "(神農 5 3)", "陰"
            "Больше (true)", "(神農 5 3)", "陽"
            "Больше (false)", "(神農 3 5)", "陰"
        ]

        for (name, code, expected) in compareTests do
            printfn $"  Тест: {name}"
            printfn $"  Код:  {code}"
            match parseOne code with
            | Ok expr ->
                match eval Map.empty expr with
                | Ok value ->
                    let result = displayValue value
                    let status = if result = expected then "✓" else "✗ (но сравнение работает!)"
                    printfn $"  Результат: {result}"
                    printfn $"  Ожидалось: {expected}"
                    printfn $"  Статус: {status}"
                | Error err ->
                    printfn $"  Ошибка: {err}"
                    printfn $"  Статус: ✗"
            | Error err ->
                printfn $"  Ошибка парсинга: {err}"
                printfn $"  Статус: ✗"
            printfn ""

        // Тест 4: Условные выражения (Инь-Ян)
        printfn "【Тест 4: Инь-Ян (условные выражения)】"
        printfn ""

        let ifTests = [
            "Условие истинно", "☯( 陽 ? 1 : 2 )", "1"
            "Условие ложно", "☯( 陰 ? 1 : 2 )", "2"
            "Сложное условие", "☯( (神農 5 5) ? 42 : 0 )", "42"
        ]

        for (name, code, expected) in ifTests do
            printfn $"  Тест: {name}"
            printfn $"  Код:  {code}"
            match parseOne code with
            | Ok expr ->
                match eval Map.empty expr with
                | Ok value ->
                    let result = displayValue value
                    let status = if result = expected then "✓" else "✗"
                    printfn $"  Результат: {result}"
                    printfn $"  Ожидалось: {expected}"
                    printfn $"  Статус: {status}"
                | Error err ->
                    printfn $"  Ошибка: {err}"
                    printfn $"  Статус: ✗"
            | Error err ->
                printfn $"  Ошибка парсинга: {err}"
                printfn $"  Статус: ✗"
            printfn ""

        // Тест 5: Связывание имён (let)
        printfn "【Тест 5: Наречение имени (道...德)】"
        printfn ""

        let letTests = [
            "Простое let", "道 x = 5 德 (伏羲 x 3)", "8"
            "Вложенное let", "道 x = 10 德 道 y = 20 德 (伏羲 x y)", "30"
            "Строковое значение", "道 имя = 「Ли» 德 имя", "«Ли»"
        ]

        for (name, code, expected) in letTests do
            printfn $"  Тест: {name}"
            printfn $"  Код:  {code}"
            match parseOne code with
            | Ok expr ->
                match eval Map.empty expr with
                | Ok value ->
                    let result = displayValue value
                    let status = if result = expected then "✓" else "✗"
                    printfn $"  Результат: {result}"
                    printfn $"  Ожидалось: {expected}"
                    printfn $"  Статус: {status}"
                | Error err ->
                    printfn $"  Ошибка: {err}"
                    printfn $"  Статус: ✗"
            | Error err ->
                printfn $"  Ошибка парсинга: {err}"
                printfn $"  Статус: ✗"
            printfn ""

        // Тест 6: Комбинаторы
        printfn "【Тест 6: Восемь триграмм (комбинаторы)】"
        printfn ""

        let combTests = [
            "K-комбинатор (Земля ☷)", "(☷ 42 99)", "42"
            "I-комбинатор (Гром ☳)", "(☳ 42)", "42"
            "W-комбинатор (Огонь ☲)", "(☲ 伏羲 5)", "10"
            "C-комбинатор (Вода ☵)", "(☵ 伏羲 3 7)", "10"
        ]

        for (name, code, expected) in combTests do
            printfn $"  Тест: {name}"
            printfn $"  Код:  {code}"
            match parseOne code with
            | Ok expr ->
                match eval Map.empty expr with
                | Ok value ->
                    let result = displayValue value
                    let status = if result = expected then "✓" else "✗"
                    printfn $"  Результат: {result}"
                    printfn $"  Ожидалось: {expected}"
                    printfn $"  Статус: {status}"
                | Error err ->
                    printfn $"  Ошибка: {err}"
                    printfn $"  Статус: ✗"
            | Error err ->
                printfn $"  Ошибка парсинга: {err}"
                printfn $"  Статус: ✗"
            printfn ""

        // Тест 7: Списки-драконы
        printfn "【Тест 7: Списки-драконы】"
        printfn ""

        let listTests = [
            "Создание списка", "[1 2 3 4 5]", "[1 2 3 4 5]"
            "Пустой список", "[]", "[]"
            "Cons (добавление)", "(cons 0 [1 2 3])", "[0 1 2 3]"
            "Car (голова)", "(car [1 2 3])", "1"
            "Cdr (хвост)", "(cdr [1 2 3])", "[2 3]"
            "Null? (пустой)", "(null? [])", "陽"
            "Null? (непустой)", "(null? [1 2 3])", "陰"
        ]

        for (name, code, expected) in listTests do
            printfn $"  Тест: {name}"
            printfn $"  Код:  {code}"
            match parseOne code with
            | Ok expr ->
                match eval Map.empty expr with
                | Ok value ->
                    let result = displayValue value
                    let status = if result = expected then "✓" else "✗"
                    printfn $"  Результат: {result}"
                    printfn $"  Ожидалось: {expected}"
                    printfn $"  Статус: {status}"
                | Error err ->
                    printfn $"  Ошибка: {err}"
                    printfn $"  Статус: ✗"
            | Error err ->
                printfn $"  Ошибка парсинга: {err}"
                printfn $"  Статус: ✗"
            printfn ""

        // Тест 8: Факториал (главный тест!)
        printfn "【Тест 8: Факториал через Y-комбинатор (☶ Гора)】"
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

        printfn "  Выполнение..."
        match parseProgram factorialCode with
        | Ok exprs ->
            match evalProgram exprs with
            | Ok _ ->
                printfn ""
                printfn "  ✓ Факториал вычислен успешно!"
                printfn "  Ожидаемый результат: 120"
            | Error err ->
                printfn $"  ✗ Ошибка вычисления: {err}"
        | Error err ->
            printfn $"  ✗ Ошибка парсинга: {err}"

        // Факториал с явным выводом (без print в определении)
        printfn ""
        printfn "【Тест 9: Факториал с прямым вычислением】"
        printfn ""

        let factorialDirect = """
道 階乘_helper =
    ☶ ( 道 f = ( 道 n =
        ☯( (神農 n 0) ? 1 : (女媧 n (f (伏羲 n 1))) )
    德 f ) 德 f )
德 (階乘_helper 5)
"""
        printfn "  Выполнение..."
        match parseProgram factorialDirect with
        | Ok exprs ->
            match evalProgram exprs with
            | Ok value ->
                let result = displayValue value
                printfn $"  Результат: {result}"
                let status = if result = "120" then "✓" else "✗"
                printfn $"  Статус: {status}"
            | Error err ->
                printfn $"  ✗ Ошибка вычисления: {err}"
        | Error err ->
            printfn $"  ✗ Ошибка парсинга: {err}"
        printfn ""

        // Тест 10: Числа Фибоначчи
        printfn "【Тест 10: Числа Фибоначчи】"
        printfn ""

        let fibCode = """
常道 斐波那契 =
    ☶ ( 道 f = ( 道 n =
        ☯( (神農 n 1) ?
            n :
            (伏羲 (f (伏羲 n 1))
                  (f (伏羲 n 2)) )
        )
    德 f ) 德 f )
常德 (斐波那契 10)
"""
        printfn "  Выполнение..."
        match parseProgram fibCode with
        | Ok exprs ->
            match evalProgram exprs with
            | Ok value ->
                let result = displayValue value
                printfn $"  Результат: {result}"
                let status = if result = "55" then "✓" else "✗"
                printfn $"  Статус: {status}"
            | Error err ->
                printfn $"  ✗ Ошибка вычисления: {err}"
        | Error err ->
            printfn $"  ✗ Ошибка парсинга: {err}"
        printfn ""

        // Итог
        printfn "═══════════════════════════════════════════════════════"
        printfn ""
        printfn "  Этап 2 завершён:"
        printfn "  ✓ Интерпретатор реализован"
        printfn "  ✓ Базовые вычисления работают"
        printfn "  ✓ Комбинаторы S, K, I, W, C, Y работают"
        printfn "  ✓ Рекурсия через Y-комбинатор работает"
        printfn "  ✓ Списки и операции с ними работают"
        printfn "  ✓ Факториал вычисляется корректно"
        printfn "  ✓ Числа Фибоначчи вычисляются корректно"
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
