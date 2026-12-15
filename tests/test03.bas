	'
	' Test contributed by Variactive-01
	' Creation date: Dec/15/2026.
	'

    OPTION MAP 4
    DIM #a, #b

    BANK SELECT 1
    #a = table(1)           ' R0 = table(1), from bank 1
    BANK SELECT 0           ' uses R0
    #b = table(1)           ' expected: bank 0's value ($B0AA)
    BANK SELECT 0
after:
    #a = table(0)
    PRINT AT 0 COLOR 7, "A="
    PRINT AT 2 COLOR 7, <>#a
    PRINT AT 20 COLOR 7, "B="
    PRINT AT 22 COLOR 7, <>#b
    PRINT AT 40 COLOR 7, "B SHOULD BE 45226"
loop:
    GOTO loop

    BANK 0
table:
    DATA $B000, $B0AA
    BANK 1
    DATA $B001, $B1AA
