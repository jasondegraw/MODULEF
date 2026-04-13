      subroutine coherx(i,extrm)
      integer i,extrm
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
c     effectue la coherence des numeros de ref a l'extremite extrm de
c       l'element i
c     extrm=1 ou 2 pour extremite 1 ou 2
c     pour cela on effectue la propagation du nuref de l'extremite
c     extrem de i a gauche et a droite jusqu'a:
c                 la premiere fissure
c              ou l'element i lui meme
 
      integer j,k,adpx,nunur(2),pt,ptt(2),l(2)
      external back
 
c      print*,'.....................................................'
c      print*,'coherx:i=',i,' extrm=',extrm
c      call dumpbd
      if(.not.fissur(i))then
        nuref (droit,i)=nuref (gauche,i)
        nuref1(droit,i)=nuref1(gauche,i)
        nuref2(droit,i)=nuref2(gauche,i)
      endif
c     adresse du point extremite
      if(extrm.eq.1)then
        adpx=adp1(i)
        nunur(gauche)=nuref1(gauche,i)
        nunur(droit) =nuref1(droit,i)
      else
        adpx=adp2(i)
        nunur(gauche)=nuref2(gauche,i)
        nunur(droit)=nuref2(droit,i)
      endif
c      print*,'coherx:adpx=',adpx,' nunur(gauche)=',nunur(gauche)
c     $                           ,' nunur(droit)=',nunur(droit)
c     creation des 2 listes l des elements adjacent a gauche et a droite
c      de i (on s'arete sur la 1ere fissure ou sur i)
      ptt(gauche)=adjabd(adpx)
      ptt(droit) =revers(adjabd(adpx))
      l(1)=nil
      l(2)=nil
      do 10 k=gauche,droit
        pt=ptt(k)
        j=nil
1       continue
        if(pt.ne.j)then
          if(j.ne.nil)then
c           on complete la liste l
            l(k)=cons(cons(caar(pt),cdar(pt)),l(k))
          endif
          if(j.eq.nil    .and.caar(pt).eq.i)then
            j=pt
          elseif(j.ne.nil    .and.caar(pt).eq.i)then
            goto 20
          elseif(j.ne.nil.and.fissur(caar(pt)))then
            goto 10
          endif
          pt=cdr(pt)
c         on reboucle eventuelement
          if(pt.eq.nil)then
            pt=ptt(k)
          endif
          goto 1
        endif
10    continue
20    continue
c     propagation en tournant des 2 cotes
      do 11 k=gauche,droit
        pt=l(k)
2       continue
        if(pt.ne.nil)then
c         selon l'extremitee qui est adjacente au point
          if(cdar(pt).eq.1)then
c           extremite 1
            if(.not.fissur(caar(pt)))then
              nuref1(gauche,caar(pt))=nunur(k)
              nuref1(droit ,caar(pt))=nunur(k)
            else
              if(k.eq.gauche)then
                nuref1(droit ,caar(pt))=nunur(k)
              else
                nuref1(gauche,caar(pt))=nunur(k)
              endif
            endif
          else
c           extremite 2
            if(.not.fissur(caar(pt)))then
              nuref2(gauche,caar(pt))=nunur(k)
              nuref2(droit ,caar(pt))=nunur(k)
            else
              if(k.eq.gauche)then
                nuref2(gauche,caar(pt))=nunur(k)
              else
                nuref2(droit ,caar(pt))=nunur(k)
              endif
            endif
          endif
          call drawad(caar(pt),0)
          pt=cdr(pt)
          goto 2
        endif
11    continue
 
c     liberation
       call freel(ptt(droit))
       j=mapc(back,l(droit))
       j=mapc(back,l(gauche))
       call freel(l(gauche))
       call freel(l(droit))
 
c      call dumpbd
c      print*,'.....................................................'
      return
      end
