pro write_vbica, ofile, data=odata, site=site, llh=NEUREF

  openw,fid,ofile,/get_lun
  printf,fid,'*   Displacements (mm)',format='(a)'
  printf,fid,'*   time           E        N        Se       Sn      Ren      U        Su      Reu     Rnu     site      long     lati', format='(a)'
  
  fmt = '(1x,F13.8,4(1x,F8.2),1x,F7.4,2(1x,F8.2),2(1x,F7.4), 1x,A9,1x,F9.4, 1x,F8.4)'
  
  for li=0ull, n_elements(odata[0,*])-1 do begin
    printf,fid,odata[*,li],site, neuref[[1,0]],format=fmt
  endfor
  free_lun, fid

end