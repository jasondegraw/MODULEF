      logical function verifd(ptdomn)
      integer ptdomn
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
      character*132 buf
      integer pt1,pt2,count
      real surfac
      external verifc,ligne,facbd,drawbd
      real verifc
      integer ligne
 
      integer numesd,ptt,ptcomp,compt,comptc,compt1,compt2
 
      print*,'verification domaine pour appli2'
      verifd=.true.
      if(ptdomn.eq.nil)then
        call scrtch('DOMAINE VIDE')
        return
      endif
c     numero de sous domaine
      numesd=caaaar(ptdomn)
      ptt=cdaaar(ptdomn)
999   continue
c     triangles ou quadrangles?
      if(car(ptt).ne.triang)then
c       liberation des composantes interieures et des elements interieur
        call freel(cdr(cdr(car(ptdomn))))
        call freel(cdr(car(car(ptdomn))))
c       les 2  pointeurs sur la bd sont'ils bons
        if(cadr(ptt).eq.nil .or. caddr(ptt).eq.nil)then
          write(buf,3009)numesd
3009      format(1x,'Sous domaine=',i4,' sera TRIANGULE car il a'
     +      ,' une mauvaise definition du 1er cote du quadrilatere')
          car(ptt)=triang
        else
          ptcomp=cadar(ptdomn)

c         nombre de points sur la premiere ligne
c         verification du nombre de points sur la composante
          comptc = nbintlk(ligne(car(car(ptcomp)),
     +          ptcomp,car(car(ptcomp))))
          if(car(ptt).eq.quadra)then
c          nombre de points sur le premier cote
           compt = nbintlk(ligne1(cadr(ptt),ptcomp,caddr(ptt)))

           if(mod(comptc-2*compt,2).ne.0)then
c           le nombre de points sur la composante est impaire
            write(buf,3800)numesd
3800        format(1x,'ATTENTION: LE NOMBRE DE POINTS DU SOUS DOMAINE'
     +            ,i4,' EST IMPAIRE ')
            call scrtch(buf)
            print*,'VERIFD:NOMBRE DE POINT SUR COMPOSANTE=',comptc
     +            ,' NOMBRE DE POINTS SUR 1ER COTE=',compt
            verifd=.false.
            return
           endif
          elseif(car(ptt).eq.bande)then
           print *, cadr(ptt),ptcomp,caddr(ptt)
           print *, cadddr(ptt),ptcomp,cadddr(cdr(ptt))
           compt1 = nbintlk(ligne1(cadr(ptt),ptcomp,caddr(ptt)))
           compt2 = nbintlk(ligne1(cadddr(ptt),ptcomp,cadddr(cdr(ptt))))
           print *,' comptc =', compt1,compt2,comptc
          else
            write(buf,'(a,i9,a)') ' type de domaine inconnue '
     +           , car(ptt),' on met des traingles '
            car(ptt)=triang
            call scrtch(buf)
          endif
        endif
      endif
      if(car(ptt).eq.triang)then
        write(buf,3000)numesd
3000    format(1x,'Sous domaine=',i4,' decoupe en TRIANGLES')
      elseif(car(ptt).eq.quadra)then
c       quadrangles
        if(cadr(ptt).eq.nil.or.caddr(ptt).eq.nil)then
          call scrtch('ERREUR VOUS N''AVEZ PAS DEFINI LE 1ER COTE!')
          return
        endif
        write(buf,3001)numesd
3001    format(1x,'Sous domaine=',i4,' decoupe en QUADRANGLES')
      elseif(car(ptt).eq.bande)then

        if(cadr(ptt).eq.nil.or.caddr(ptt).eq.nil)then
          call scrtch('ERREUR VOUS N''AVEZ PAS DEFINI LE 1ER COTE!')
          return
        endif
        write(buf,3101)numesd
3101    format(1x,'Sous domaine=',i4,' decoupe en BANDE(triangle)')
      else
c       quadrangles decoupes en triangles
c       coins traites ou pas
        if(cadddr(ptt).eq.oui)then
c         triangles reguliers ou pas?
          if(car(cddddr(ptt)).eq.oui)then
            write(buf,3002)numesd
3002        format(1x,'Sous domaine=',i4,' decoupe en QUADRANGLES'
     +               ,' eux memes decoupes en triangles reguliers'
     +               ,', coins traites')
          else
            write(buf,3003)numesd
3003       format(1x,'Sous domaine=',i4,' decoupe en QUADRANGLES'
     +            ,' eux memes decoupes non regulierement en triangles'
     +            ,', coins traites')
          endif
        else
c         triangles reguliers ou pas?
            if(car(cddddr(ptt)).eq.oui)then
            write(buf,3004)numesd
3004        format(1x,'Sous domaine=',i4,' decoupe en QUADRANGLES'
     +            ,' eux memes decoupes  en triangles reguliers'
     +            ,', coins non traites')
          else
            write(buf,3005)numesd
3005        format(1x,'Sous domaine=',i4,' decoupe en QUADRANGLES'
     +            ,' eux memes decoupes non regulierement en triangles'
     +            ,', coins non traites')
          endif
        endif
      endif
      call scrtch(buf)
 
      pt1=cdr(car(ptdomn))
c     parcourt des composantes
      count=0
1     continue
      if(pt1.ne.nil)then
        count=count+1
        if(car(pt1).eq.nil)then
          call scrtch('VERIFD:On detruit ce domaine ,il est verole')
          call freed(ptdomn)
          ptdomn=nil
          verifd=.false.
          return
        else
          surfac=verifc(car(pt1))
          if(count.eq.1)then
c           composante exterieure
            if(surfac.lt.0.)then
              call scrtch('VERIFD:COMPOSANTE EXTERIEURE'
     +                   // ' DE SURFACE NEGATIVE')
              print*,'VERIFD: COMPOSANTE EXTERIEURE NEGATIVE',surfac
              verifd=.false.
            endif
          else
c           composante interieure
            if(surfac.gt.0.)then
              call scrtch('VERIFD:COMPOSANTE INTERIEURE'
     +                   // ' DE SURFACE POSITIVE')
              print*,'VERIFD: COMPOSANTE INTERIEURE POSITIVE',surfac
              verifd=.false.
            endif
          endif
        endif
        pt1=cdr(pt1)
        goto 1
      endif
      pt1=cdr(car(car(ptdomn)))
c     parcourt des elements interieurs
2     continue
      if(pt1.ne.nil)then
        if(    bd(0,car(pt1)).ne.point
     +    .and.bd(0,car(pt1)).ne.segmen
     +    .and.bd(0,car(pt1)).ne.arc
     +    .and.bd(0,car(pt1)).ne.spline)then
          call scrtch('ON RETIRE UNE REF VEROLEE A UN ELEMENT'
     +             // ' INTERIEUR')
          print*,' DE TYPE:',bd(0,car(pt1)),pt1
          pt2=pt1
          pt1=cdr(pt1)
          if(ptdomn.ne.nil)then
            cdr(car(car(ptdomn)))=removx(car(pt2),cdr(car(car(ptdomn))))
          endif
          verifd=.false.
        else
          pt1=cdr(pt1)
        endif
        goto 2
      endif
      end
