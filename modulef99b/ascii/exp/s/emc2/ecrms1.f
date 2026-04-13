      subroutine ecrms1 (nf,refpts,reftri)
      include 'ext_flisp.ins'
      include 'emc2_commons.ins'
      integer refpts(0:mxbd),reftri(mxbd)
 
      integer i,j,k,nf,j1,j2,cas,nbbd,pt,nb
 
      write(nf,*) nbt,nbs,nba,nbsd,' -- nbt,nbs,nba,nbsd------'
      write(nf,'(a)') '-version2-  coordonnee des sommets ------  '
      write(nf,'(2(3(1x,1pe12.5),1x,i5,2x))')
     +           ((cr(i,j),i=1,2),abcurv(j),nsorig(j),j=1,nbs)
      write(nf,'(a)') '-- arete du maillage-----------------------'
      write(nf,499) ((aretbd(i,j),i=1,2),j=1,nba)
      write(nf,'(a)') '-version2- numero des sommets des triangles'
      write(nf,498) ((nsea(i,j),i=1,3),apavue(j),j=1,nbt)
      write(nf,'(a)') '--pointeur des sous domaine des triangles ---'
     +        //' read *, (reft(i),i=1,nbt)'
      write(nf,499) (reft(i),i=1,nbt)
 
      write(nf,'(a)') '-- reference  des sous domaines  ---------------'
     +         //   'read *,(refsd(j),j=1,nbsd)'
      write(nf,497) (refsd(j),ptorsd(j),strfsd(j)
     +        ,((trfsd(j1,j2,j),j1=1,3),j2=1,3),j=1,nbsd)
      
      refpts(0)=0
      do 20 i=1,finbd3
       refpts(i)=videsd
20    continue
c   ----- boucle sur tout les ref d'arete et de sommet (cas = nba, nbs)
      j = 0
      do 30 cas = 1,2
        if(cas.eq.1) then
          nb = nba
        else
          nb = nbs
        endif
        do 40 i=1,nb
          if (cas.eq.1) then 
            k = abs(refa(i))
          else
            k = abs(refs(i))
          endif
          if(refpts(k).eq.videsd) then
            j = j + 1
            reftri(j)=k
            refpts(k) = j
            if(bd(0,k).ne.point) then
              if(refpts(nuref1(gauche,k)).eq.videsd) then
               j = j + 1
               reftri(j)=nuref1(gauche,k)
               refpts(reftri(j)) = j
              endif
              if(refpts(nuref2(gauche,k)).eq.videsd) then
               j = j + 1
               reftri(j)=nuref2(gauche,k)
               refpts(reftri(j)) = j
              endif
            endif
          endif
40      continue
30    continue
      nbbd = j
      write (nf,'(a)') ' --pointeur des sommets sur la BD---------'
     +            //' read *,refs(i),i=1,nbs) '
      write(nf,499) (sign(abs(refpts(abs(refs(i)))),refs(i)),i=1,nbs)
      write (nf,'(a)') ' --pointeur des arete sur la BD-----------'
     +           //' read *,refa(i),i=1,nbs) '
      write(nf,499) (abs(refpts(abs(refa(i)))),i=1,nba)
      write(nf,*) nbbd ,' -- nbbd =  nb d''arcs et de segments'
     +             //',de points de la BD --'
      write(nf,'(a)')  ' -version2- bd =  read *,''type'''
     +             //'bd(i,j),i=1,5),nuref(GAUCHE,j),j=1,nbbd '
 
      do 50 i=1,nbbd
       k = reftri(i)
       if(bd(0,k).eq.arc) then
        write (nf,*)'''arc    ''',(bd(j,k),j=1,5)
     +        ,nuref(gauche,k),abs(refpts(nuref1(gauche,k)))
     +        ,abs(refpts(nuref2(gauche,k)))
     +        ,nuref(droit,k),abs(refpts(nuref1(droit,k)))
     +        ,abs(refpts(nuref2(droit,k)))
     +        ,nbnode(k),raison(k),fissur(k)
       elseif(bd(0,k).eq.point) then
        write (nf,*)'''point  ''',(bd(j,k),j=1,2),0.,0.,0.
     +        ,nuref(gauche,k),0,0,0,0,0,0,1.,.false.
       elseif(bd(0,k).eq.segmen) then
        write (nf,*)'''segment''',(bd(j,k),j=1,4),0.
     +        ,nuref(gauche,k),abs(refpts(nuref1(gauche,k)))
     +        ,abs(refpts(nuref2(gauche,k)))
     +        ,nuref(droit,k),abs(refpts(nuref1(droit,k)))
     +        ,abs(refpts(nuref2(droit,k)))
     +        ,nbnode(k),raison(k),fissur(k)
       elseif(bd(0,k).eq.spline) then
        write (nf,*)'''spline''',(bd(j,k),j=1,2),0.,0.,0.
     +        ,nuref(gauche,k),abs(refpts(nuref1(gauche,k)))
     +        ,abs(refpts(nuref2(gauche,k)))
     +        ,nuref(droit,k),abs(refpts(nuref1(droit,k)))
     +        ,abs(refpts(nuref2(droit,k)))
     +        ,nbnode(k),raison(k),fissur(k)
        pt = bd(2,k)
45      continue
        if(pt.ne.nil) then
          write (nf,*) '''pt spline''',(bd(j,car(pt)),j=1,2)
          pt=cdr(pt)
          goto 45
        endif
      else
        write (nf,*) '..ERREUR.. ',bd(0,k)
     +              ,' l''element de bd inconnue dans ecrmsh'
        write ( *,*) '..ERREUR.. ',bd(0,k)
     +              ,' l''element de bd inconnue dans ecrmsh'
      endif
50    continue
499   format(/,10(1x,i6))
498   format(/,3(3(1x,i6),1x,i1))
497   format( /,1(3(1x,i15),3(/3(1x,1pd25.16))) )
      return
      end
