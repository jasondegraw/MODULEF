      subroutine mark_fen(pope,ptf)
      logical pope
      integer ptf
c   en in:
c     pope = true si on doit poper la fenetre designee
c     ptf = numero de la fenetre
      include 'td2d.ins'
c ======================================================================
      integer res,i
      integer snlev,slevl(maxfen) 
        
      if(pope)then
        snlev=nlev
        do i=1,nlev
          slevl(i)=levl(i)
        enddo
      endif
      call markf(.false.,res) ! on demarque la fenetre marquee
      fmark=ptf
      if(pope)then
        nlev=snlev
        do i=1,nlev     ! restauration de nlev et levl abimes par markf 
          levl(i)=slevl(i)
        enddo
        lev=levl(1)
        call pop_fen(pope)  ! pop et marquage 
      endif
      call markf(.true.,res)  ! on marque 
      call ini_menus
      end
