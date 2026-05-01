System.Console.OutputEncoding <- System.Text.Encoding.UTF8// 1. Модуль з логікою гри (Вимога 2 - простори імен/модулі)
module RpgGameLogic =
   
    type CharacterClass = Warrior | Mage | Rogue
    
    type Item = 
        | Potion of HealAmount: int
        | Scroll of SpellName: string
        | Gold of Amount: int

    // Узагальнений тип 
    type Chest<'T> = {
        Id: int
        Content: 'T
        IsLocked: bool
    }

    // Запис героя з нативною колекцією List 
    type Hero = {
        Name: string
        Class: CharacterClass
        Inventory: Item list
        CurrentHP: int
        MaxHP: int
    }

   
    
    // Робота з Option 
    let openChest (chest: Chest<'T>) =
        if chest.IsLocked then
            printfn "Скриня %d замкнена!" chest.Id
            None
        else
            printfn "Скриня %d відкрита. Знайдено вміст." chest.Id
            Some chest.Content

    let tryFindPotion (inventory: Item list) =
        inventory |> List.tryFind (function | Potion _ -> true | _ -> false)

    // Робота з Result 
    let drinkPotion (hero: Hero) =
        match tryFindPotion hero.Inventory with
        | None -> Error "У вас немає зілля лікування!"
        | Some (Potion amount) ->
            if hero.CurrentHP >= hero.MaxHP then
                Error "Здоров'я вже повне!"
            else
                let newHP = min (hero.CurrentHP + amount) hero.MaxHP
                let idx = List.findIndex (fun i -> i = Potion amount) hero.Inventory
                let newInv = hero.Inventory |> List.indexed |> List.filter (fun (i,_) -> i <> idx) |> List.map snd
                Ok { hero with CurrentHP = newHP; Inventory = newInv }
        | _ -> Error "Помилка!"


// 2. Головний модуль програми
module Program =
    open RpgGameLogic 

    [<EntryPoint>] 
    let main argv =
        
        let myHero = {
            Name = "Geralt"
            Class = Warrior
            Inventory = [Gold 100; Potion 25; Scroll "Fireball"]
            CurrentHP = 50
            MaxHP = 100
        }

        printfn "--- Результати роботи програми ---"
        printfn "Початковий стан: %s має %d HP та %d предметів." myHero.Name myHero.CurrentHP myHero.Inventory.Length

        // Тестуємо зілля
        match drinkPotion myHero with
        | Ok updatedHero -> 
            printfn "Ви випили зілля! Нове HP: %d. Предметів залишилось: %d" updatedHero.CurrentHP updatedHero.Inventory.Length
        | Error msg -> 
            printfn "Помилка: %s" msg

        // Тестуємо скриню
        let magicChest = { Id = 1; Content = Scroll "Invisibility"; IsLocked = false }
        match openChest magicChest with
        | Some item -> printfn "Ви отримали нову річ: %A" item
        | None -> printfn "Скриня була порожня або зачинена."

        0 // Повертаємо 
