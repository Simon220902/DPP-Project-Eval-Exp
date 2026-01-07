import "arithmetic"

entry parse_to_primitive s =
  -- #none | #some [](i64, #production u8 | #terminal u8 (i64, i64))
  (match parse s
  case #some a ->
    map (\ (p, rule) ->
          match rule
          case #production pi -> (p, 0u8, pi, -1i64, -1i64) -- 0 stands for production
          case #terminal ti (start, end) -> (p, 1u8, ti, start, end)  -- 1 stands for terminal
        ) a
  case #none -> [])
  |> unzip5
    