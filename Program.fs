open System

type Condition =
    | Expr of string
    | And of Condition list
    | Or of Condition list

let rec renderCondition condition =
    match condition with
    | Expr expr ->
        expr

    | And conditions ->
        conditions
        |> List.map renderCondition
        |> List.map (fun s -> $"({s})")
        |> String.concat " AND "

    | Or conditions ->
        conditions
        |> List.map renderCondition
        |> List.map (fun s -> $"({s})")
        |> String.concat " OR "

type JoinClause(
    joinType: string,
    tableName: string,
    alias: string,
    condition: string
) =
    member _.JoinType = joinType
    member _.TableName = tableName
    member _.Alias = alias
    member _.Condition = condition

type Model(?aliasName: string) =
    let aliasName = defaultArg aliasName ""

    member _.AliasName = aliasName

    abstract member TableName : string
    default _.TableName = ""

    member this.Select(columns: Column list) =
        Select(columns, this)

and Column(
    model: Model,
    name: string,
    ?alias: string
) =
    let alias = defaultArg alias ""

    member _.Name = name
    member _.Alias = alias

    member _.AliasName =
        if String.IsNullOrWhiteSpace(model.AliasName) then
            model.TableName
        else
            model.AliasName

and Select(
    columns: Column list,
    model: Model
) =
    let cols =
        columns
        |> List.map (fun c ->
            let fullName = $"{c.AliasName}.{c.Name}"

            if String.IsNullOrWhiteSpace c.Alias then
                fullName
            else
                $"{fullName} AS {c.Alias}"
        )
        |> String.concat ", "

    let mutable joins : JoinClause list = []
    let mutable whereCondition : Condition option = None

    member this.InnerJoin(
        joinModel: Model,
        condition: string
    ) =
        joins <-
            joins @ [
                JoinClause(
                    "INNER JOIN",
                    joinModel.TableName,
                    joinModel.AliasName,
                    condition
                )
            ]

        this

    member this.LeftJoin(
        joinModel: Model,
        condition: string
    ) =
        joins <-
            joins @ [
                JoinClause(
                    "LEFT JOIN",
                    joinModel.TableName,
                    joinModel.AliasName,
                    condition
                )
            ]

        this

    member this.Where(condition: Condition) =
        whereCondition <- Some condition
        this

    member _.Query =
        let fromPart =
            if String.IsNullOrWhiteSpace model.AliasName then
                $"FROM {model.TableName}"
            else
                $"FROM {model.TableName} {model.AliasName}"

        let joinSql =
            joins
            |> List.map (fun j ->
                let aliasPart =
                    if String.IsNullOrWhiteSpace j.Alias then
                        ""
                    else
                        $" {j.Alias}"

                $"{j.JoinType} {j.TableName}{aliasPart} ON {j.Condition}"
            )
            |> String.concat " "

        let whereSql =
            match whereCondition with
            | Some condition ->
                let rendered = renderCondition condition
                $"WHERE {rendered}"
            | None ->
                ""

        [
            $"SELECT {cols}"
            fromPart
            joinSql
            whereSql
        ]
        |> List.filter (fun s -> not (String.IsNullOrWhiteSpace s))
        |> String.concat " "

//WITH TABLE & COLUMN ALIASES
type UserModel() =
    inherit Model("u")

    override _.TableName = "Users"

type OrderModel() =
    inherit Model("o")

    override _.TableName = "Orders"

let users = UserModel()
let orders = OrderModel()

let query_with_aliases =
    users
        .Select([
            Column(users, "Id", "user_id")
            Column(users, "Name", "user_name")
            Column(orders, "Total", "order_total")
        ])
        .InnerJoin(
            orders,
            "user_id = o.UserId"
        )
        .Where(
            And [
                Expr "user_id = 1"
                Or [
                    Expr "order_total > 100"
                    Expr "order_total = 0"
                ]
            ]
        )

printfn "%s" query_with_aliases.Query


//WITHOUT TABLE & COLUMN ALIASES
type UserModel2() =
    inherit Model("users")

    override _.TableName = "Users"

type OrderModel2() =
    inherit Model("orders")

    override _.TableName = "Orders"

let users2 = UserModel2()
let orders2 = OrderModel2()

let query_without_aliases =
    users2
        .Select([
            Column(users2, "Id")
            Column(users2, "Name")
            Column(orders2, "Total")
        ])
        .InnerJoin(
            orders2,
            "users.Id = orders.UserId"
        )
        .Where(
            And [
                Expr "users.Id = 1"
                Or [
                    Expr "orders.Total > 100"
                    Expr "orders.Total = 0"
                ]
            ]
        )

printfn "%s" query_without_aliases.Query
