open System

type 't binTree =
    | Node of 't * 't binTree * 't binTree
    | NULL

let rec insert inputTree inputValue =
    match inputTree with
    | NULL -> Node(inputValue, NULL, NULL)
    | Node(value, left, right) -> 
        if inputValue < value then 
            Node(value, insert left inputValue, right) 
        elif inputValue > value then 
            Node(value, left, insert right inputValue) 
        else 
            inputTree
let rnd = Random()     

let makeRandomString length =
    Array.init length (fun _ -> char (rnd.Next(97, 123))) // Диапазон [97, 123)
    |> String
let rec makeBinTree inputTree nodesCount = 
    match nodesCount with
    | 0 -> inputTree
    | _ ->
        // printf "Введите строку : "
        // let newValue = Console.ReadLine()
        let randLength = rnd.Next(1, 5)
        let newValue = makeRandomString randLength
        let tempTree = insert inputTree newValue
        makeBinTree tempTree (nodesCount - 1)

let rec printSimple inputTree =
    match inputTree with
    | NULL -> () 
    | Node (data, leftNode, rightNode) ->
        printf "%A " data   
        printSimple  leftNode         
        printSimple  rightNode  

let rec printSorted inputTree =
    match inputTree with
    | NULL -> () 
    | Node (data, leftNode, rightNode) ->
        printSorted  leftNode         
        printf "%A " data   
        printSorted  rightNode  
        
let rec foldTree inputTree  = 
    match inputTree with 
    | NULL -> 0
    | Node (data : string, leftNode, rightNode) -> 
        data.Length + foldTree leftNode + foldTree rightNode

let rec printTreeForm inputString inputTree = 
    match inputTree with
    | NULL -> ()
    | Node(data, leftNode, rightNode) -> 
        printTreeForm(inputString + "   ") rightNode
        printfn "%s%A" inputString data
        printTreeForm(inputString + "   ") leftNode

[<EntryPoint>]
let main args = 
    let rec treeNodeCount () = 
        printfn "Введите кол-во элементов начального дерева"
        let nodeCount = Console.ReadLine() 
        match System.Int32.TryParse(nodeCount) with
        | (true, n) when n > 0 -> n
        | _ -> 
            printfn "Ошибка ввода. Повторите операцию"
            treeNodeCount ()
    
    let nodesCount = treeNodeCount()
    printfn "Заполнение начального дерева"
    let firstTree = makeBinTree NULL nodesCount
    
    printf "Вывод дерева : "
    printSimple firstTree
    printfn ""

    printf "Вывод в отсортированном виде : "
    printSorted firstTree
    printfn ""

    printfn "Вывод в виде дерева : "
    printTreeForm "" firstTree
    printfn ""



    let charsCount = foldTree firstTree
    printfn "Cуммарная длина строк : %i" charsCount
    0
