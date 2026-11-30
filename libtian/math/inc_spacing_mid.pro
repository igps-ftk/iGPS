;==========================================================
; Function: inc_spacing_mid
; Purpose: Create a symmetric array with dense spacing in the middle
;          and gradually sparse spacing toward both ends
;          Spacing pattern: ..., 3x, 2x, 1x, 1x, 2x, 3x, ...
; Inputs:
;   xmin - minimum value of the array
;   xmax - maximum value of the array
;   npts - number of points
; Output:
;   Symmetric coordinate array with dense center
;==========================================================
FUNCTION inc_spacing_mid, xmin, xmax, npts

    n = npts
    arr = FLTARR(n)
    
    ; Generate symmetric step pattern
    half = (n - 1) / 2
    steps = FLTARR(n - 1)
    
    FOR i = 0, half - 1 DO BEGIN
        steps[i]        = half - i    ; left side: decreasing
        steps[n - 2 - i] = half - i   ; right side: symmetric
    ENDFOR
    
    ; Normalize steps to match total range (xmax - xmin)
    steps = steps / TOTAL(steps) * (xmax - xmin)
    
    ; Build coordinate array
    arr[0] = xmin
    FOR i = 1, n - 1 DO BEGIN
        arr[i] = arr[i - 1] + steps[i - 1]
    ENDFOR
    
    RETURN, arr
END

pro inc_spacing_mid
x = inc_spacing_mid(0.0, 100.0, 11)
PRINT, x

end