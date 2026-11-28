10 rem petscii demonstration
20 rem basic65 mode for emacs
25 border 0
26 background 0
30 print "{swlc}{wht}{clr}";
40 print "{rvon} BASIC65 PETSCII DEMO {rvof}"
50 print
150 rem colors
160 print "{red}RED"
170 print "{grn}GREEN"
180 print "{blu}BLUE"
190 print "{yel}YELLOW"
200 print "{cyn}CYAN"
210 print "{pur}PURPLE"
220 print "{wht}"
230 rem repetition syntax
240 print "REPETITION:"
250 print "{10 CBM-A}"
260 print "{CBM-A*10}"
270 print "{10CBM-A}"
280 print
290 rem graphic characters
300 print "GRAPHIC CHARACTERS:"
310 print "{CBM-A}{CBM-B}{CBM-C}{CBM-D}{CBM-E}"
320 print "{CBM-F}{CBM-G}{CBM-H}{CBM-I}{CBM-J}"
330 print
340 rem different notations
350 print "DIFFERENT NOTATIONS:"
360 print "{rvon}SYMBOLIC{rvof}"
370 print "{$12}HEXADECIMAL{$92}"
380 print "{18}DECIMAL{146}"
390 print
400 print "{wht}END OF DEMONSTRATION"
410 getkey a$
