      integer function valmotcle(str)
      character*(*) str
c==========================================================
      integer i,j,l
      include 'yg_mots_cles.ins'
      
      l=len(str)
      do i=1,nbcles
        if(l.eq.nbc(i))then
          do j=1,nbc(i)
            if(cles(adr(i)+j-1).ne.str(j:j))then
              goto 1
            endif
          enddo
          valmotcle=val(i)
          return
        endif
1       continue
      enddo
      valmotcle=0
      end
