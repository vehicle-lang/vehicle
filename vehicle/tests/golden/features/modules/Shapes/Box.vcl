lower : Real
lower = 0

upper : Real
upper = 1

inBox : Real -> Bool
inBox x = lower <= x <= upper
