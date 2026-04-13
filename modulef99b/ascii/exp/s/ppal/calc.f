      program calc
      external calc_ana,actio1,calc_scan
      logical actio1
      integer calc_scan
      integer i,calc_ana
      CALL ESPION('CALC')
      i=calc_ana(actio1,calc_scan)
      end  
