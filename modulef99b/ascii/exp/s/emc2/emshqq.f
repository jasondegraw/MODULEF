      subroutine emshqq (t,opt,err)
      integer t,opt,err
      include 'emc2_commons.ins'
      integer ta,tt,i,j,k,count,aa,cas
      real xx,yy
      logical emshcv
      external emshcv
      if(t.ge.0.and.t.le.nbt) then
c       le tableau work sert de marque de 1 a nbt et de pile apres nbt+1
        tt = t
        do 10 i=1,nbt
          work(i) =0
10      continue
        cas = 2
        if(t.eq.0) goto 100
15      continue
        i = nbtmx + 3
        work(i-2) = 0
        work(i-1) = tt
        work(i) = 6
        call emshtr (tt,opt)
        work(tt) = -1

20      continue
c----  -------------------------------
c      en w(i) => numero de l'arete courante
c      en w(i-1) => numero du triangle courant
c      en w(i-2) = compteur 
c----  -------------------------------
        if(i.gt.nbtmx) then
          work(i-2)=work(i-2)+1
          if(work(i-2).le.3) then
            work(i)=work(i)+1
            if(work(i).eq.7) work(i) = 4
            if(emshcv(cr,nsea,work(i),work(i-1),cosmnq,cosmxq)) then
              ta=nsea(work(i),work(i-1)) / (2**3)
              if(work(ta).eq.0) then
c----  ---------  empile ------------
c            -- on marque avec le pere --
                aa = nsea(work(i),work(i-1)) - ta * 8
                work(ta) = work(i-1)
                call emshtr (ta,opt)
            xx = (cr(1,nsea(1,ta))+cr(1,nsea(2,ta))+cr(1,nsea(3,ta)))/3
            yy = (cr(2,nsea(1,ta))+cr(2,nsea(2,ta))+cr(2,nsea(3,ta)))/3
            call mov2to (xx,yy)
            tt = work(i-1)
            xx = (cr(1,nsea(1,tt))+cr(1,nsea(2,tt))+cr(1,nsea(3,tt)))/3
            yy = (cr(2,nsea(1,tt))+cr(2,nsea(2,tt))+cr(2,nsea(3,tt)))/3
            call lin2to (xx,yy)
                i=i+3
                work(i-2) = 0
                work(i-1) = ta
                work(i  ) = aa
c----  --------- fin empile --------
              endif
            endif
          else
c----  -----  depile  ----------------------
            tt = work(i-1)
            count = 0
            do 30 j=4,6
              ta=nsea(j,tt)
              if(ta.gt.0) then
                ta = ta / (2**3)
                if(work(ta).eq.tt.and.apavue(ta).eq.0) then
c                 on compte les fils triangles
                  count = count + 1
                  k = j
                endif
              endif
30          continue
            if(count.eq.1) then
               call emshqa (k,tt,opt,err)
            elseif(count.eq.2) then
             if(i-3.gt.nbtmx) then
               call emshqa (0,tt,opt,err)
c              on marque les 2 triangles generes reft(tt) et reft(reft(t
               if(err.eq.0) then
                 work(reft(tt)      ) = work(tt)
                 work(reft(reft(tt))) = work(tt)
                 call emshtr (work(i-4),opt)
               else
c            xx = (cr(1,nsea(1,tt))+cr(1,nsea(2,tt))+cr(1,nsea(3,tt)))/3
c            yy = (cr(2,nsea(1,tt))+cr(2,nsea(2,tt))+cr(2,nsea(3,tt)))/3
c                 call txt2d ('0',1,xx,yy)
c                 pause 'decoupe en 3 quadrangles'
               endif
             else
               call emshqa (k,tt,opt,err)
               if(err.ne.0) then
c            xx = (cr(1,nsea(1,tt))+cr(1,nsea(2,tt))+cr(1,nsea(3,tt)))/3
c            yy = (cr(2,nsea(1,tt))+cr(2,nsea(2,tt))+cr(2,nsea(3,tt)))/3
c                 call txt2d ('0',1,xx,yy)
c                 pause 'decoupe en 1 quadrangle'
               endif
             endif
c            else
c               print *,'tt=',tt,', count =',count
            endif
            i=i-3
c---------  fin  depile ------------------------------
          endif
          goto  20
        endif
100     continue
        if(t.eq.0) then
c        recherche d'une autre racine 
c        on commence par recherche 
c             les traingle avec 2 aretes frontieres    (cas 2)
c        puis   les triangles avec 1 aretes frontieres (cas 1)
c        puis   les triangles avec 0 aretes frontieres (cas 0)
         do 120 i=1,nbt
          if(work(i).eq.0.and.nsea(1,i).gt.0) then
            if(cas .ne.0 ) then
              k = 0
              do 110 j=4,6
               if(nsea(j,i).le.0) k = k + 1
110           continue
              if(cas.ne.k) goto 120
            endif
            tt=i
            goto 15
          endif
120      continue
         cas = cas - 1
         if(cas.ge.0) goto 100
        endif
      endif
      end
