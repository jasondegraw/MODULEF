      integer function adjatr(tete)
      integer tete
c
c     in ;
c         tete = tete de liste des elements de bd dont une extremitee es
c             chaque cons a son car qui pointe sur un cons dont le car p
c             la bd et dont le cdr est le numero de l'extremitee qui pas
c     out:
c     la liste est triee par angle/ox croissant des tangentes aux adjace
c     les recherches se font entre 1 et ptbd
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
      external atgadj
      real atgadj
 
      integer mxcrit
      parameter (mxcrit=1024)
 
      real x1,y1,x2,y2,criter(mxcrit)
      integer i,k,indx,ref(mxcrit),extrm(mxcrit),pt
 
      adjatr=nil
      indx=0
      pt=tete
1     continue
c     pour tous les elements adjacents au point
      if(pt.ne.nil)then
        i=caar(pt)
        k=cdar(pt)
        x1=bd(1,adp1(i))
        y1=bd(2,adp1(i))
        x2=bd(1,adp2(i))
        y2=bd(2,adp2(i))
c       calcul de l'angle/ox de la tangente a l'adjacent
        indx=indx+1
        if(indx.gt.mxcrit)then
          call scrtch('ADJATR:ERREUR: PLUS DE PLACE POUR TRIER')
          return
        endif
        if(k.eq.1)then
          criter(indx)= atgadj(i,k,x1,y1,x2,y2)
        else
          criter(indx)= atgadj(i,k,x2,y2,x1,y1)
        endif
        ref(indx)=i
        extrm(indx)=k
        pt=cdr(pt)
        goto 1
      endif
c     trie des elements adjacents en xx,yy
      if(indx.eq.0)then
c       pas d'adjacents en ce point
        return
      elseif(indx.gt.1)then
c       trie selon criter croissant
        call srtri2(criter,ref,extrm,indx)
      endif
      do 2 i=indx,1,-1
        adjatr=cons(cons(ref(i),extrm(i)),adjatr)
2     continue
      call freel(tete)
      end
