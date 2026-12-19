import Div7.Gen
namespace Div7
-- binary-ish sanity checks on tiny patterns (all should be false: wrong languages)
#eval checkString "[07]+"
#eval checkString "(0|7|14|21)+"
#eval (parse "(0|7)+[18]?").isSome
#eval (parse "a").isSome
end Div7
