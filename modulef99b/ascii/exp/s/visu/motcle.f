      character*32 function motcle(v,l)
      integer v,l
      integer i,j
      include 'yg_mots_cles.ins'
c===========================================================

      motcle=' '
      l=1
      do i=1,nbcles
        if(val(i).eq.v)then
          l=min(32,nbc(i))  ! nombre de caracteres du mot cle
          do j=1,l
            motcle(j:j)=cles(adr(i)+j-1)
          enddo
          return
        endif
      enddo
      end
