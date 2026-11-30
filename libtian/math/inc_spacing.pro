FUNCTION inc_spacing, xmin, xmax, nx

  dx = 2d0 * (xmax - xmin) / ((nx - 1d0) * nx)
  
  ; 1*dx, 2*dx, 3*dx ...
  arr = FLTARR(nx)
  arr[0] = xmin
  
  FOR i = 1, nx-1 DO BEGIN
    arr[i] = arr[i-1] + i * dx
  ENDFOR  
  
  return, arr
  
END

PRO INC_SPACING

  PRINT,inc_spacing(1,50,10)
END