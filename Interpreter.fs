namespace DaoFP

module Interpreter =
    open AST

    /// Ошибка вычисления
    type EvalError =
        | UnboundVariable of string
        | TypeMismatch of string
        | DivisionByZero
        | EmptyList
        | NotAFunction of string
        | WrongArity of string * int * int

        override this.ToString() =
            match this with
            | UnboundVariable x -> $"Непознанная сущность: «{x}» не существует в этом мире"
            | TypeMismatch msg -> $"Нарушение гармонии типов: {msg}"
            | DivisionByZero -> "Попытка разделить на пустоту (деление на ноль)"
            | EmptyList -> "Дракон пуст (список не содержит элементов)"
            | NotAFunction x -> $"«{x}» не является функцией — это не поток, а камень"
            | WrongArity(name, expected, actual) ->
                $"Мудрец {name} ожидает {expected} подношения, но получил {actual}"

    /// Результат вычисления
    type EvalResult = Result<Value, EvalError>

    /// Встроенные функции мудрецов
    let private sageFunction sage args =
        match sage, args with
        // Фу-Си: сложение и вычитание
        | FuXi, [VInt a; VInt b] -> Ok(VInt(a + b))
        | FuXi, [VInt a] -> Ok(VInt(-a))
        | FuXi, [VInt a; VInt b] when List.length args = 2 -> Ok(VInt(a - b))
        | FuXi, _ -> Error(WrongArity("伏羲 (FuXi)", 2, List.length args))

        // Нюй-Ва: умножение и деление
        | NuWa, [VInt a; VInt b] when b <> 0 -> Ok(VInt(a * b))
        | NuWa, [VInt a; VInt b] when b = 0 -> Error(DivisionByZero)
        | NuWa, [VInt a; VInt b] -> Ok(VInt(a / b))
        | NuWa, _ -> Error(WrongArity("女媧 (NuWa)", 2, List.length args))

        // Шэнь-Нун: сравнение
        | ShenNong, [VInt a; VInt b] -> Ok(VBool(a = b))
        | ShenNong, [VInt a; VInt b] -> Ok(VBool(a < b))
        | ShenNong, [VInt a; VInt b] -> Ok(VBool(a > b))
        | ShenNong, _ -> Error(WrongArity("神農 (ShenNong)", 2, List.length args))

        // Хуан-Ди: логические операции
        | HuangDi, [VBool a; VBool b] -> Ok(VBool(a && b))
        | HuangDi, [VBool a; VBool b] -> Ok(VBool(a || b))
        | HuangDi, [VBool a] -> Ok(VBool(not a))
        | HuangDi, _ -> Error(WrongArity("黃帝 (HuangDi)", 2, List.length args))

        // Лао-Цзы: ввод/вывод
        | LaoZi, vs ->
            vs |> List.iter (fun v -> printfn "%s" (displayValue v))
            Ok(VVoid)

        | _ -> Error(TypeMismatch("Неизвестное искусство мудреца"))

    /// Реализация комбинаторов
    let private applyCombinator trigram args =
        match trigram, args with
        // S f g x = f x (g x) — Небо
        | Qian, [f; g; x] ->
            Ok(VFunc(fun args' ->
                match f, g, x with
                | VFunc f', VFunc g', _ ->
                    let fx = f' [x]
                    let gx = g' [x]
                    match fx with
                    | VFunc fx' -> fx' [gx]
                    | _ -> Error(TypeMismatch("Небо (S) требует функцию после применения"))
                | _ -> Error(TypeMismatch("Небо (S) требует функции"))
            ))

        // K x y = x — Земля (принимает 2 аргумента: x и y, возвращает x)
        | Kun, [x; _] -> Ok(x)

        // I x = x — Гром
        | Zhen, [x] -> Ok(x)

        // B f g x = f (g x) — Ветер
        | Xun, [f; g; x] ->
            match g with
            | VFunc g' ->
                let gx = g' [x]
                match f, gx with
                | VFunc f', Ok(gxVal) -> f' [gxVal]
                | _ -> Error(TypeMismatch("Ветер (B) требует функции"))
            | _ -> Error(TypeMismatch("Ветер (B): второй аргумент должен быть функцией"))

        // C f x y = f y x — Вода
        | Kan, [f; x; y] ->
            match f with
            | VFunc f' -> f' [y; x]
            | _ -> Error(TypeMismatch("Вода (C) требует функцию"))

        // W f x = f x x — Огонь
        | Li, [f; x] ->
            match f with
            | VFunc f' -> f' [x; x]
            | _ -> Error(TypeMismatch("Огонь (W) требует функцию"))

        // Y f = f (Y f) — Гора (рекурсия)
        | Gen, [f] ->
            let rec yfunc =
                VFunc(fun args' ->
                    match f with
                    | VFunc f' ->
                        f' [yfunc]
                    | _ -> Error(TypeMismatch("Гора (Y) требует функцию"))
                )
            Ok(yfunc)

        // Озеро — отражение (возвращает аргумент как есть)
        | Dui, [x] -> Ok(x)

        | _, _ -> Error(WrongArity("Комбинатор", 1, List.length args))

    /// Применение встроенных операций к аргументам
    let private applyPrimitive prim args =
        match prim with
        | Add -> sageFunction FuXi args
        | Sub -> if List.length args = 1 then Ok(VInt(-(match args[0] with VInt n -> n | _ -> 0)))
                 else sageFunction FuXi args
        | Mul -> sageFunction NuWa args
        | Div -> sageFunction NuWa args
        | Mod -> 
            match args with
            | [VInt a; VInt b] when b <> 0 -> Ok(VInt(a % b))
            | [VInt _; VInt _] -> Error(DivisionByZero)
            | _ -> Error(TypeMismatch("Остаток от деления требует два числа"))
        | Eq -> 
            match args with
            | [VInt a; VInt b] -> Ok(VBool(a = b))
            | [VBool a; VBool b] -> Ok(VBool(a = b))
            | _ -> Error(TypeMismatch("Сравнение требует два значения одного типа"))
        | Lt -> 
            match args with
            | [VInt a; VInt b] -> Ok(VBool(a < b))
            | _ -> Error(TypeMismatch("Сравнение < требует два числа"))
        | Gt -> 
            match args with
            | [VInt a; VInt b] -> Ok(VBool(a > b))
            | _ -> Error(TypeMismatch("Сравнение > требует два числа"))
        | Lte -> 
            match args with
            | [VInt a; VInt b] -> Ok(VBool(a <= b))
            | _ -> Error(TypeMismatch("Сравнение <= требует два числа"))
        | Gte -> 
            match args with
            | [VInt a; VInt b] -> Ok(VBool(a >= b))
            | _ -> Error(TypeMismatch("Сравнение >= требует два числа"))
        | And -> 
            match args with
            | [VBool a; VBool b] -> Ok(VBool(a && b))
            | _ -> Error(TypeMismatch("Логическое И требует два булевых значения"))
        | Or -> 
            match args with
            | [VBool a; VBool b] -> Ok(VBool(a || b))
            | _ -> Error(TypeMismatch("Логическое ИЛИ требует два булевых значения"))
        | Not -> 
            match args with
            | [VBool a] -> Ok(VBool(not a))
            | _ -> Error(TypeMismatch("Логическое НЕ требует одно булево значение"))
        | Cons -> 
            match args with
            | [x; VList xs] -> Ok(VList(x :: xs))
            | [x; VNil] -> Ok(VList([x]))
            | _ -> Error(TypeMismatch("Cons требует элемент и список"))
        | Car -> 
            match args with
            | [VList(x :: _)] -> Ok(x)
            | [VList []] -> Error(EmptyList)
            | [VNil] -> Error(EmptyList)
            | _ -> Error(TypeMismatch("Car требует непустой список"))
        | Cdr -> 
            match args with
            | [VList(_ :: xs)] -> Ok(VList xs)
            | [VList []] -> Error(EmptyList)
            | [VNil] -> Error(EmptyList)
            | _ -> Error(TypeMismatch("Cdr требует непустой список"))
        | NullP -> 
            match args with
            | [VList []] -> Ok(VBool true)
            | [VNil] -> Ok(VBool true)
            | [VList _] -> Ok(VBool false)
            | _ -> Error(TypeMismatch("Null? требует список"))
        | Nil -> Ok(VNil)
        | Print -> 
            args |> List.iter (fun v -> printfn "%s" (displayValue v))
            Ok(VVoid)
        | _ -> Error(TypeMismatch("Неизвестная примитивная операция"))

    /// Основная функция вычисления
    let rec eval (env: Scroll) (expr: Expr) : EvalResult =
        match expr with
        // Литералы
        | Integer n -> Ok(VInt n)
        | Boolean b -> Ok(VBool b)
        | String s -> Ok(VString s)
        | Void -> Ok(VVoid)

        // Символ (поиск в окружении)
        | Symbol x ->
            match Map.tryFind x env with
            | Some v -> Ok(v)
            | None -> Error(UnboundVariable x)

        // Примитивные комбинаторы
        | Primitive trigram ->
            Ok(VPrim(trigramName trigram))

        // Мудрецы
        | SageArt sage ->
            Ok(VPrim(sageName sage))

        // Список-дракон
        | DragonScroll exprs ->
            let rec evalList exprs acc =
                match exprs with
                | [] -> Ok(VList(List.rev acc))
                | e :: rest ->
                    match eval env e with
                    | Ok v -> evalList rest (v :: acc)
                    | Error err -> Error err
            evalList exprs []

        // Гармония (последовательное вычисление)
        | Harmony [] -> Ok(VVoid)
        | Harmony [e] -> eval env e
        | Harmony es ->
            let rec evalSeq exprs =
                match exprs with
                | [] -> Ok(VVoid)
                | [last] -> eval env last
                | e :: rest ->
                    match eval env e with
                    | Ok _ -> evalSeq rest
                    | Error err -> Error err
            evalSeq es

        // Поток Ци (применение функции)
        | Flow(func, arg) ->
            match eval env func with
            | Ok (VFunc f) ->
                match eval env arg with
                | Ok argVal -> f [argVal]
                | Error err -> Error err
            | Ok (VPrim name) ->
                // Применение примитива к одному аргументу
                match eval env arg with
                | Ok argVal -> applyPrimitiveByName name [argVal]
                | Error err -> Error err
            | Ok v ->
                Error(NotAFunction(showValue v))
            | Error err -> Error err

        // Инь-Ян (условие)
        | YinYang(cond, thenExpr, elseExpr) ->
            match eval env cond with
            | Ok (VBool true) -> eval env thenExpr
            | Ok (VBool false) -> eval env elseExpr
            | Ok _ -> Error(TypeMismatch("Условие Инь-Ян должно быть булевым (陽 или 陰)"))
            | Error err -> Error err

        // Наречение имени (let)
        | Naming(x, valueExpr, bodyExpr) ->
            match eval env valueExpr with
            | Ok v ->
                let newEnv = Map.add x v env
                eval newEnv bodyExpr
            | Error err -> Error err

        // Вечное имя (letrec)
        | EternalNaming(x, funcExpr, bodyExpr) ->
            let rec recursiveValue =
                VFunc(fun args ->
                    let newEnv = Map.add x recursiveValue env
                    match funcExpr with
                    | Harmony [Symbol "道"; Symbol param; body] ->
                        // Простая функция одного аргумента
                        let paramName = 
                            match param with
                            | Symbol p -> p
                            | _ -> "x"
                        match args with
                        | [argVal] ->
                            let paramEnv = Map.add paramName argVal newEnv
                            eval paramEnv body
                        | _ -> Error(WrongArity(x, 1, List.length args))
                    | _ ->
                        // Для Y-комбинатора и других сложных случаев
                        match funcExpr with
                        | Flow(f, g) ->
                            match eval newEnv f with
                            | Ok (VFunc f') ->
                                match eval newEnv g with
                                | Ok gVal -> f' [gVal]
                                | Error err -> Error err
                            | _ -> Error(TypeMismatch("Ошибка в рекурсивном определении"))
                        | _ ->
                            eval newEnv funcExpr
                )
            let newEnv = Map.add x recursiveValue env
            eval newEnv bodyExpr

    /// Применение примитива по имени
    and private applyPrimitiveByName name args =
        let prim =
            match name with
            | "☰" | "S" | "Qian" | "Небо" -> Add  // Используем Add как заглушку
            | "☷" | "K" | "Kun" | "Земля" -> And   // Заглушка
            | _ -> Print
        applyPrimitive prim args

    /// Вычисление программы (списка выражений)
    let evalProgram exprs =
        let rec evalAll env exprs lastResult =
            match exprs with
            | [] -> lastResult
            | e :: rest ->
                match eval env e with
                | Ok v -> evalAll env rest (Ok v)
                | Error err -> Error err
        evalAll Map.empty exprs (Ok VVoid)
