      integer function mshele (tt,s4,ra4)
c-----------------------------------------------------------------------
c     but: donne les sommet de l'element t
c   1)  si tt est negatif on donne toujours les sommets de l'element 
c      construit a partir du triangle   abs(tt)
c   2)   si tt est positif on ne donne les sommets que si c'est triangle ou
c        si c'est un quadrangle forme des triangles tt et tt1 et tt>tt1
c       le second cas permet de ne pas dupliquer les quadrangles
c out:  ra4 les ref des 3 ou 4 aretes 
c-----------------------------------------------------------------------
      include 'emc2_commons.ins'
      integer t,tt,s4(4),ra4(4)
      integer  mod3(3),i,j,k
      integer rfsomm,rfaret
      external rfsomm,rfaret
      data mod3/2,3,1/
      t = abs(tt)
      if(t.gt.0.and.t.le.nbt ) then
       if(nsea(1,t).gt.0) then
          if(apavue(t).ge.1.and.apavue(t).le.3) then
            i = nsea(apavue(t)+3,t)
            j = i/(2**3)
cx            i = i - (2**3)*j
            if(j.gt.0.and.j.gt.tt) then
              k = mod3(apavue(t))
              s4(1) =  nsea(k,t)
              ra4(1) =  rfaret(t,k+3)
              k = mod3(k)
              s4(2) =  nsea(k,t)
              ra4(2) =  rfaret(t,k+3)
              k = mod3(k)
              s4(3) =  nsea(k,t)
              k = mod3(apavue(j))
              ra4(3) =  rfaret(j,k+3)
              k = mod3(k)
              s4(4) = nsea (k,j)
              ra4(4) = rfaret(j,k+3)
              mshele = 4
            else
              mshele = 0
            endif
          else
            s4(1)=nsea(1,t)
            s4(2)=nsea(2,t)
            s4(3)=nsea(3,t)
            ra4(1)=rfaret(t,4)
            ra4(2)=rfaret(t,5)
            ra4(3)=rfaret(t,6)
            mshele = 3
          endif
        else
          mshele = 0
        endif
      else
        mshele = 0
      endif
      end
