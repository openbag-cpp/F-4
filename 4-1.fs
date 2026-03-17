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
let rec makeBinTree inputTree nodesCount = 
    match nodesCount with
    | 0 -> inputTree
    | _ ->
        let newValue = rnd.Next(1, 100)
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
        
let rec mapTree inputTree subFun = 
    match inputTree with
    | NULL -> NULL
    | Node (data, leftNode, rightNode) -> 
        let newData = subFun data
        let newLeft = mapTree leftNode subFun
        let newRight = mapTree rightNode subFun
        Node (newData, newLeft, newRight)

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
    
    printf "Вывод начального дерева : "
    printSimple firstTree
    printfn ""

    printf "Вывод в отсортированном виде : "
    printSorted firstTree
    printfn ""
    
    printfn "Вывод в виде дерева" 
    printTreeForm "" firstTree
    let rec floatNum () = 
        printfn "Введите число для деления элементов дерева"
        let num = Console.ReadLine() 
        match System.Double.TryParse(num) with
        | (true, n) when n <> 0 -> n
        | _ -> 
            printfn "Ошибка ввода. Повторите операцию"
            floatNum()
    let floatSub = floatNum()

    let resultTree = 
        mapTree firstTree (fun x -> float x / floatSub)
    printf "Вывод итогового дерева : "
    printSimple resultTree
    printfn ""

    printf "Вывод в отсортированном виде : "
    printSorted resultTree 
    printfn ""
    printfn "Вывод в виде дерева" 
    printTreeForm "" resultTree

    0
