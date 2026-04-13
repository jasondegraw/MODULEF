      subroutine getfen(nu,lev0)
      integer nu,lev0
      include 'td2d.ins'
       
      integer i,ptf

      nlev=0
      levl(1)=0
      lev0=0     ! lev = premiere fenetre 
      do i=level,1,-1
        ptf=stkfen(i)
        if(ptf.eq.nu)then  ! recherche le numero de la fenetre
          nlev=1
          levl(nlev)=i
          call touch_fen(i) ! empile les fenetres qui touchent la fenetre de niveau i 
          lev0=levl(1)
          return
        endif
      enddo
      end
