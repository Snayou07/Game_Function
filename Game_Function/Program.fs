module RpgGameLogic =

    //РОЗМІЧЕНІ ОБ'ЄДНАННЯ
    // в) Розмічені об'єднання

    // Клас персонажа
    type CharacterClass = Warrior | Mage | Rogue

    // Предмет у інвентарі
    type Item =
        | Potion of HealAmount: int
        | Scroll of SpellName: string
        | Gold   of Amount: int

    //ЗАПИСИ
    // б) Записи

    // Узагальнений запис скрині 
    type Chest<'T> = {
        Id       : int
        Content  : 'T
        IsLocked : bool
    }

    // Запис героя
    type Hero = {
        Name      : string
        Class     : CharacterClass
        Inventory : Item list
        CurrentHP : int
        MaxHP     : int
    }

    //ФУНКЦІЇ 

    // Спроба знайти зілля в інвентарі — конвеєр |>
    //е) Конвеєри
    let tryFindPotion (inventory: Item list) =
        inventory |> List.tryFind (function | Potion _ -> true | _ -> false)

    //КОРТЕЖІ
    //а) Кортежі
    // Повертає короткий "знімок" стану героя у вигляді кортежу (ім'я, поточне HP, макс HP)
    let heroSnapshot (hero: Hero) : string * int * int =
        (hero.Name, hero.CurrentHP, hero.MaxHP)

    // Розпаковує кортеж і друкує стан героя
    //а) Кортежі (деструктуризація)
    let printSnapshot (snapshot: string * int * int) =
        let (name, cur, max) = snapshot
        printfn "Герой: %s | HP: %d / %d" name cur max

    //КАРРОВАНА ФУНКЦІЯ
    //г) Функції у каррованій формі
    // Лікує героя на задану кількість HP (два окремі аргументи → каррування)
    let healHero (amount: int) (hero: Hero) : Hero =
        let newHP = min (hero.CurrentHP + amount) hero.MaxHP
        { hero with CurrentHP = newHP }

    //ЧАСТКОВО ЗАСТОСОВАНІ ФУНКЦІЇ
    //д) Частково застосовані функції (створені на основі власних)
    // Фіксуємо перший аргумент (кількість HP) — отримуємо спеціалізовані лікарі
    let healBy10  = healHero 10
    let healBy25  = healHero 25
    let healBy50  = healHero 50

    //РОБОТА З Option 
    //ж) Зіставлення зі зразком (pattern matching)
    let openChest (chest: Chest<'T>) =
        if chest.IsLocked then
            printfn "Скриня %d замкнена!" chest.Id
            None
        else
            printfn "Скриня %d відкрита. Знайдено вміст." chest.Id
            Some chest.Content

    //РОБОТА З Result
    //е) Конвеєри + ж) Pattern matching + if-then-else
    let drinkPotion (hero: Hero) : Result<Hero, string> =
        match tryFindPotion hero.Inventory with
        | None ->
            Error "У вас немає зілля лікування!"
        | Some (Potion amount) ->
            if hero.CurrentHP >= hero.MaxHP then
                Error "Здоров'я вже повне!"
            else
                let newHP  = min (hero.CurrentHP + amount) hero.MaxHP
                let idx    = List.findIndex (fun i -> i = Potion amount) hero.Inventory
                //е) Конвеєр |>
                let newInv =
                    hero.Inventory
                    |> List.indexed
                    |> List.filter (fun (i, _) -> i <> idx)
                    |> List.map snd
                Ok { hero with CurrentHP = newHP; Inventory = newInv }
        | Some _ ->
            Error "Несподіваний тип предмету!"

    //КОМПОЗИЦІЯ ФУНКЦІЙ
    //е) Композиція >>
    // Складаємо дві функції: спочатку healBy25, потім healBy10 → лікує на 35 HP разом
    let healBy35 = healBy25 >> healBy10


//ГОЛОВНИЙ МОДУЛЬ 
module Program =
    open RpgGameLogic

    [<EntryPoint>]
    let main _ =
       
        System.Console.OutputEncoding <- System.Text.Encoding.UTF8

        //Створення героя 
        let myHero = {
            Name      = "Geralt"
            Class     = Warrior
            Inventory = [ Gold 100; Potion 25; Scroll "Fireball" ]
            CurrentHP = 50
            MaxHP     = 100
        }

        printfn "===== Результати роботи програми ====="

        //Кортеж: знімок стану героя
        //а) Кортежі
        let snap = heroSnapshot myHero
        printfn "\n[Кортеж] Початковий стан героя:"
        printSnapshot snap

        //Зілля через drinkPotion (Result)
        printfn "\n[Result + Pattern Matching] Спроба випити зілля:"
        match drinkPotion myHero with
        | Ok updatedHero ->
            printfn "Ви випили зілля! Нове HP: %d. Предметів залишилось: %d"
                updatedHero.CurrentHP updatedHero.Inventory.Length
        | Error msg ->
            printfn "Помилка: %s" msg

        //Частково застосована функція healBy10
        //д) Частково застосовані функції
        printfn "\n[Часткове застосування] healBy10 застосований до героя:"
        let heroAfterHeal = healBy10 myHero
        printfn "HP після healBy10: %d" heroAfterHeal.CurrentHP

        //Композиція: healBy35 = healBy25 >> healBy10
        //е) Композиція
        printfn "\n[Композиція функцій] healBy35 (healBy25 >> healBy10):"
        let heroAfterComposed = healBy35 myHero
        printfn "HP після healBy35: %d" heroAfterComposed.CurrentHP

        //Відкриття скрині (Option)
        printfn "\n[Option + if-then-else] Відкриття скрині:"
        let magicChest = { Id = 1; Content = Scroll "Invisibility"; IsLocked = false }
        match openChest magicChest with
        | Some item -> printfn "Ви отримали: %A" item
        | None      -> printfn "Скриня була порожня або зачинена."

        //Замкнена скриня
        let lockedChest = { Id = 2; Content = Gold 500; IsLocked = true }
        match openChest lockedChest with
        | Some item -> printfn "Ви отримали: %A" item
        | None      -> printfn "Скриня %d недоступна." lockedChest.Id

        0 // Код завершення програми
