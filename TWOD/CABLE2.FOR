C--------------------------------------------------------------------------
C     THIS IS A PROGRAM FOR GEOMETRIC NONLINEAR ANALYSIS OF 2-D CABLE
C     STRUCTURES USING STANDARD NEWTON-RAPHSON TECHNIQUE
C----------------------------------------------------------------------------
      PROGRAM CABLE2
      DIMENSION X0(100),Y0(100),JN(200),JP(200),NDOF(200),
     *          RLP(200),RMP(200),RLQ(200),RMQ(200),
     *          RL0(200),AE(200),RL(300),
     *          SK(100,100),U(200),V(200),E(200),P(200),
     *          RLN(300),P0(200),UF(300),DELX(300),DISP(300),
     *          ICOL(100),
     *          XD(100),YD(100)
      CHARACTER*16, INFN,OUTFN
      INTEGER NJ,NM,NLJ,NSJ
      ITER=0
      PTN=0.0
      ERROR=0.01
      WRITE(6,*)'ENTER INPUT FILENAME (MAXIMUM 16 CHARACTERS)'
      READ(5,*)INFN
      WRITE(6,*)'ENTER OUTPUT FILENAME (MAXIMUM 16 CHARACTERS)'
      READ(5,*)OUTFN
      OPEN(8,FILE=INFN)
      OPEN(1,FILE=OUTFN)
C-    INPUT OF DATA
      WRITE(6,*)
      WRITE(6,*)'***READING IN DATA***'
      WRITE(6,*)
      READ(8,*) NJ,NM,NLJ,NSJ
      NDF=NJ*2
C-    INPUT OF JOINT COORDINATES
      CALL JCOOR(NJ,X0,Y0)
C-    INPUT OF MEMBER CONNECTIVITY AND MATERIAL PROPERTIES
      CALL MDATA(NM,JN,JP,AE)
C-    INPUT OF LOAD VECTOR
      CALL LOAD(NDF,RL,NLJ)
C-    INPUT OF BOUNDARY CONDITIONS
      CALL BOUND(NDF,NDOF,NSJ)
      WRITE(6,*)
      WRITE(6,*)'***ANALYSIS***'
      WRITE(6,*)
C-    COMPUTATION OF DIRECTION COSINES FOR THE MEMBERS
      CALL DIRCOS(NJ,NM,X0,Y0,JN,JP,RLP,RMP,RLQ,RMQ,RL0)
C-    INITIALIZATION OF DISPLACEMENTS AND PRESTRESS
      CALL INIT(NM,U,V,P0,NDF,DISP)
C-    COMPUTATION OF BASIC MEMBER DISPLACEMENTS AND BASIC MEMBER FORCES
      CALL BASIC(NM,RL0,U,V,E,P0,P,AE)
C-    PRINTING INPUT DATA
      CALL OUT1(NJ,NM,X0,Y0,RL,JN,JP,RL0,AE,P0,NDF)
   20 ITER=ITER+1
      WRITE(6,*)'iteration',ITER
C-    COMPUTATION OF STRUCTURAL STIFFNESS AND INTERNAL SYSTEM OF FORCES
      CALL ASSEM(SK,NM,JN,JP,RLP,RMP,RLQ,RMQ,
     *               RL0,U,V,E,P,AE,RLN,NDF)
C-    COMPUTATION OF THE UNBALANCED (INEQUILIBRIUM) LOAD VECTOR
      DO 40 I=1,NDF
   40 UF(I)=RL(I)-RLN(I)
C-    MODIFICATION OF THE SYSTEM EQUATIONS FOR BOUNDARY CONDITIONS
      CALL MODIF(NDF,SK,UF,DISP,NDOF)
C-    SOLUTION FOR INCREMENTAL DISPLACEMENT
      CALL GE(NDF,SK,UF,DELX,ICOL)
C-    COMPUTING CURRENT DISPLACEMENTS
      DO 50 I=1,NDF
   50 DISP(I)=DISP(I)+DELX(I)
C-    COMPUTATION OF INTERMEDIATE DISPLACEMENTS
      CALL INDISP(NM,U,V,RLP,RMP,RLQ,RMQ,
     *               DISP,NDF,JN,JP)
C-    COMPUTATION OF BASIC MEMBER DISPLACEMENTS AND BASIC MEMBER FORCES
      CALL BASIC(NM,RL0,U,V,E,P0,P,AE)
C-    CHECKING CONVERGENCE
      CTN=0.0
      DO 60 I=1,NDF
   60 CTN=CTN+DISP(I)*DISP(I)
      CTN=SQRT(CTN)/NDF
      CIN=CTN-PTN
      CIN=CIN/CTN
      PTN=CTN
C-    SCANNING FOR SLACK MEMBERS
      CALL SLACK(NM,P,AE)
      IF(ITER.EQ.1) THEN
      WRITE(1,*)'RESULTS AFTER ITERATION NO.1 (LINEAR SOLUTION)'
      CALL OUT2(NJ,NM,P,DISP,NDF,P0,X0,Y0,XD,YD)
      GO TO 20
      END IF
      IF(ABS(CIN).GE.ERROR) GO TO 20
C-    PRINTING THE RESULTS
      WRITE(1,*)'CONVERGED AT ITERATION NO.',ITER
      CALL OUT2(NJ,NM,P,DISP,NDF,P0,X0,Y0,XD,YD)
      CLOSE(1)
      CLOSE(8)

      END
C-----------------------------------------------------------------------------
      SUBROUTINE JCOOR(NJ,X0,Y0)
C---------------------------------------------------------------------------
C     THIS SUBROUTINE IS USED TO INPUT JOINT COORDINATES AND
C     JOINT DEGREES OF FREEDOM
C---------------------------------------------------------------------------
      DIMENSION X0(NJ),Y0(NJ)
      WRITE(6,*)'joint coordinates ...'
      DO 10 I=1,NJ
   10 READ(8,*) X0(I),Y0(I)
      RETURN
      END
C----------------------------------------------------------------------------
      SUBROUTINE MDATA(NM,JN,JP,AE)
C----------------------------------------------------------------------------
C     THIS SUBROUTINE IS USED TO ENTER MEMBER-JOINT CONNECTIVITY MATRIX AND
C     AE-VALUE FOR EACH MEMBER
C----------------------------------------------------------------------------
      DIMENSION JN(NM),JP(NM),AE(NM)
      WRITE(6,*)'member connectivity & axial stiffnesses ...'
      DO 10 I=1,NM
   10 READ(8,*) JN(I),JP(I),AE(I)
      RETURN
      END
C---------------------------------------------------------------------------
      SUBROUTINE LOAD(NDF,RL,NLJ)
C----------------------------------------------------------------------------
C     THIS SUBROUTINE IS USED TO ENTER EXTERNAL LOAD VECTOR
C----------------------------------------------------------------------------
      DIMENSION RL(NDF)
      WRITE(6,*)'nodal loads ...'
      DO 10 I=1,NDF
   10 RL(I)=0.0
      DO 20 I=1,NLJ
      READ(8,*)JL
      K=(JL-1)*2+1
   20 READ(8,*) RL(K),RL(K+1)
      RETURN
      END
C----------------------------------------------------------------------------
      SUBROUTINE BOUND(NDF,NDOF,NSJ)
C---------------------------------------------------------------------------
C     THIS SUBROUTINE SPECIFIES BOUNDARY CONDITIONS
C---------------------------------------------------------------------------
      DIMENSION NDOF(NDF)
      WRITE(6,*)'boundary conditions ...'
      DO 10 I=1,NDF
   10 NDOF(I)=0
      DO 20 I=1,NSJ
      READ(8,*)JS
      K=(JS-1)*2+1
   20 READ(8,*) NDOF(K),NDOF(K+1)
      RETURN
      END
C----------------------------------------------------------------------------
      SUBROUTINE DIRCOS(NJ,NM,X0,Y0,JN,JP,RLP,RMP,RLQ,RMQ,RL0)
C-----------------------------------------------------------------------------
C     THIS SUBROUTINE COMPUTES DIRECTION COSINES FOR EACH MEMBER
C-----------------------------------------------------------------------------
      DIMENSION X0(NJ),Y0(NJ),JN(NM),JP(NM),RLP(NM),RMP(NM),
     *          RLQ(NM),RMQ(NM),RL0(NM)
      DO 10 I=1,NM
      A=X0(JP(I))-X0(JN(I))
      B=Y0(JP(I))-Y0(JN(I))
      RL0(I)=SQRT(A*A+B*B)
      RLP(I)=A/RL0(I)
      RMP(I)=B/RL0(I)
      RLQ(I)=-RMP(I)
      RMQ(I)=RLP(I)
   10 CONTINUE
      RETURN
      END
C----------------------------------------------------------------------------
      SUBROUTINE INIT(NM,U,V,P0,NDF,DISP)
C-----------------------------------------------------------------------------
C     THIS SUBROUTINE IS USED TO INITIALIZE THE INTERMEDIATE DISPLACEMENTS
C     U,V AND INITIAL PRESTRESS
C-----------------------------------------------------------------------------
      DIMENSION U(NM),V(NM),P0(NM),DISP(NDF)
      DO 10 I=1,NM
      U(I)=0.0
      V(I)=0.0
   10 READ(8,*)P0(I)
      DO 20 I=1,NDF
   20 DISP(I)=0.0
      RETURN
      END
C-----------------------------------------------------------------------------
      SUBROUTINE BASIC(NM,RL0,U,V,E,P0,P,AE)
C-----------------------------------------------------------------------------
C     THIS SUBROUTINE IS USED TO COMPUTE BASIC DISPLACEMENTS AND BASIC
C     MEMBER FORCES
C-----------------------------------------------------------------------------
      DIMENSION RL0(NM),U(NM),V(NM),E(NM),P0(NM),P(NM),AE(NM)
      DO 10 I=1,NM
      A=RL0(I)+U(I)
      B=V(I)
      E(I)=SQRT(A*A+B*B)-RL0(I)
   10 P(I)=P0(I)+AE(I)*E(I)/RL0(I)
      RETURN
      END
C------------------------------------------------------------------------
      SUBROUTINE SLACK(NM,P,AE)
C------------------------------------------------------------------------
C     THIS SUBROUTINE REDUCES STIFFNESS OF SLACK MEMBERS TO ZERO
C------------------------------------------------------------------------
      DIMENSION P(NM),AE(NM)
      ZR=1.0E-20
      DO 10 I=1,NM
      IF(P(I).LT.0.0) THEN
      AE(I)=ZR
      P(I)=0.0
      END IF
   10 CONTINUE
      RETURN
      END
C--------------------------------------------------------------------------
      SUBROUTINE ASSEM(SK,NM,JN,JP,RLP,RMP,RLQ,RMQ,
     *                     RL0,U,V,E,P,AE,RLN,NDF)
C-------------------------------------------------------------------------
C     THIS SUBROUTINE ASSEMBLES STRUCTURAL STIFFNESS FROM CONTRIBUTIONS
C     OF INDIVIDUAL MEMBER STIFFNESSES AND COMPUTES INTERNAL SYSTEM OF FORCES
C-----------------------------------------------------------------------------
      DIMENSION SK(NDF,NDF),JN(NM),JP(NM),RLP(NM),RMP(NM),
     *          RLQ(NM),RMQ(NM),
     *          T1(2,2),T2(2,2),RL0(NM),U(NM),V(NM),E(NM),
     *          P(NM),AA(1,2),D(2,2),SS(2,2),AAT(2,1),AE(NM),
     *          S11(2,2),S12(2,2),S21(2,2),S22(2,2),T1T(2,2),T2T(2,2),
     *          WS(2,2),RLN(NDF),TMP(2,1)
C-    INITIALIZATION OF INTERNAL SYSTEM OF FORCES AND STRUCTURAL STIFFNESS
      DO 10 I=1,NDF
      RLN(I)=0.0
      DO 10 J=1,NDF
   10 SK(I,J)=0.0
      DO 100 I=1,NM
      NC=(JN(I)-1)*2
      ND=(JP(I)-1)*2
C-    ASSEMBLY OF MATRIX T1 AND T2
      CALL ASST(NM,I,RLP,RMP,RLQ,RMQ,T1,T2)
C-    ASSEMBLY OF MATRIX AA
      CALL ASSAA(NM,I,RL0,U,V,E,AA)
C-    ASSEMBLY OF MATRIX D
      CALL ASSD(NM,I,RL0,U,V,E,P,D)
C-    COMPUTATION OF MEMBER STIFFNESSES IN INTERMEDIATE COORDINTE SYSTEM
C-    SS AND CONTRIBUTIONS TO THE STRUCTURAL STIFFNESS-S11,S12,S21 & S22
C-    TRANSPOSING MATRIX AA INTO AAT
      CALL MTRAN(1,2,AA,AAT)
C-    MULTIPLICATION OF MATRIX AAT BY AA
      CALL MMULT(2,1,2,AAT,AA,SS)
C-    MULTIPLICATION OF MATRIX SS BY AE/L-VALUE
      G=AE(I)/RL0(I)
      CALL MSMULT(2,2,SS,G)
C-    ADDITION OF THE ABOVE RESULT TO MATRIX D
      CALL MADD(2,2,SS,D,SS)
C-    COMPUTATION OF SUBMATRICES S11,S12,S21 & S22
      CALL MTRAN(2,2,T1,T1T)
      CALL MMULT(2,2,2,T1T,SS,WS)
      CALL MMULT(2,2,2,WS,T1,S11)
      CALL MMULT(2,2,2,WS,T2,S12)
      CALL MTRAN(2,2,S12,S21)
      CALL MTRAN(2,2,T2,T2T)
      CALL MMULT(2,2,2,T2T,SS,WS)
      CALL MMULT(2,2,2,WS,T2,S22)
C-    COMPUTATION OF INTERNAL SYSTEM OF FORCES FOR THE GIVEN MEMBER
      CALL MMULT(2,2,1,T1T,AAT,TMP)
      DO 60 K=1,2
   60 RLN(NC+K)=RLN(NC+K)+TMP(K,1)*P(I)
      CALL MMULT(2,2,1,T2T,AAT,TMP)
      DO 80 K=1,2
   80 RLN(ND+K)=RLN(ND+K)+TMP(K,1)*P(I)
C-    ASSEMBLY OF STRUCTURAL STIFFNESS SK BY PUTTING S11,S12,S21 & S22
C-    IN THEIR RESPECTIVE POSITIONS
      DO 85 IN=1,2
      IC=NC+IN
      ID=ND+IN
      DO 85 LN=1,2
      JC=NC+LN
      JD=ND+LN
      SK(IC,JC)=SK(IC,JC)+S11(IN,LN)
      SK(IC,JD)=SK(IC,JD)+S12(IN,LN)
      SK(ID,JC)=SK(ID,JC)+S21(IN,LN)
      SK(ID,JD)=SK(ID,JD)+S22(IN,LN)
   85 CONTINUE
  100 CONTINUE
      RETURN
      END
C--------------------------------------------------------------------------
      SUBROUTINE MODIF(NDF,SK,UF,DISP,NDOF)
C--------------------------------------------------------------------------
C     THIS SUBROUTINE IS USED TO MODIFY SYSTEM EQUATION BY CONSIDERING
C     THE BOUNDARY CONDITIONS
C--------------------------------------------------------------------------
      DIMENSION SK(NDF,NDF),UF(NDF),NDOF(NDF),DISP(NDF)
      DO 10 I=1,NDF
      IF(NDOF(I).EQ.1) THEN
      DO 20 J=1,NDF
      UF(J)=UF(J)-SK(J,I)*DISP(I)
      SK(J,I)=0.0
   20 SK(I,J)=0.0
      SK(I,I)=1.0
      UF(I)=DISP(I)
      END IF
   10 CONTINUE
      RETURN
      END
C---------------------------------------------------------------------------
      SUBROUTINE INDISP(NM,U,V,RLP,RMP,RLQ,RMQ,
     *                     DISP,NDF,JN,JP)
C---------------------------------------------------------------------------
C     THIS SUBROUTINE COMPUTES DISPLACEMENTS IN INTERMEDIATE
C     COORDINATE SYSTEM
C----------------------------------------------------------------------------
      DIMENSION U(NM),V(NM),RLP(NM),RMP(NM),RLQ(NM),
     *          RMQ(NM),DISP(NDF),
     *          JN(NM),JP(NM)
      DO 40 I=1,NM
      NC=(JN(I)-1)*2+1
      ND=(JP(I)-1)*2+1
      XA=DISP(NC)
      YA=DISP(NC+1)
      XB=DISP(ND)
      YB=DISP(ND+1)
      U(I)=RLP(I)*(XB-XA)+RMP(I)*(YB-YA)
      V(I)=RLQ(I)*(XB-XA)+RMQ(I)*(YB-YA)
   40 CONTINUE
      RETURN
      END
C-----------------------------------------------------------------------------
      SUBROUTINE OUT1(NJ,NM,X0,Y0,RL,JN,JP,RL0,AE,P0,NDF)
C-----------------------------------------------------------------------------
C     THIS SUBROUTINE IS USED TO PRINT INPUT DATA
C-----------------------------------------------------------------------------
      DIMENSION X0(NJ),Y0(NJ),RL(NDF),JN(NM),JP(NM),RL0(NM),
     *          AE(NM),P0(NM)
      WRITE(1,100)
      WRITE(1,110)
      WRITE(1,120)
      DO 10 I=1,NJ
      K=(I-1)*2+1
   10 WRITE(1,130)I,X0(I),Y0(I),RL(K),RL(K+1)
      WRITE(1,140)
      WRITE(1,150)
      DO 20 I=1,NM
   20 WRITE(1,160)I,JN(I),JP(I),RL0(I),AE(I),P0(I)
      WRITE(1,*)
      WRITE(1,*)
  100 FORMAT(1X,'NONLINEAR ANALYSIS OF CABLE STRUCTURES'/,
     *       1X,'--------------------------------------'//)
  110 FORMAT(1X,'JOINT COORDINATES AND LOADS:',/)
  120 FORMAT(1X,'JOINT',5X,'X-COOR',6X,'Y-COOR',6X,'X-LOAD',6X,'Y-LOAD')
  130 FORMAT(1X,I5,4(2X,E10.3))
  140 FORMAT(//1X,'MEMBER-JOINT INCIDENCE AND MEMBER PROPERTIES:'/)
  150 FORMAT(1X,'MEMBER NEGATIVE POSITIVE    LENGTH     AE-VALUE    P0'/
     *          '           JOINT    JOINT')
  160 FORMAT(1X,I6,1X,I8,1X,I8,1X,E10.3,2X,E10.3,3X,E10.3)
      RETURN
      END
C-----------------------------------------------------------------------------
      SUBROUTINE OUT2(NJ,NM,P,DISP,NDF,P0,X0,Y0,XD,YD)
C-----------------------------------------------------------------------------
C     THIS SUBROUTINE IS USED TO PRINT OUT THE RESULTS
C-----------------------------------------------------------------------------
      DIMENSION P(NM),DISP(NDF),P0(NM),X0(NJ),Y0(NJ)
      DIMENSION XD(NJ),YD(NJ)
      WRITE(1,170)
      DO 30 I=1,NJ
      J=(I-1)*2+1
      XD(I)=X0(I)+DISP(J)
      YD(I)=Y0(I)+DISP(J+1)
   30 WRITE(1,180)I,DISP(J),DISP(J+1),XD(I),YD(I)
      WRITE(1,190)
      DO 40 I=1,NM
   40 WRITE(1,200)I,P(I),(P(I)-P0(I))
  170 FORMAT(1X,'JOINT DISPLACEMENT:',//,
     *          ' JOINT    X-DISP      Y-DISP')
  180 FORMAT(1X,I5,4(2X,E10.3))
  190 FORMAT(/1X,'MEMBER FORCES:',/
     *           ' MEMBER    FORCE   CHANGE IN PRETENSION' )
  200 FORMAT(1X,I5,2(2X,E10.3))
      RETURN
      END
C------------------------------------------------------------------------------
      SUBROUTINE ASST(NM,I,RLP,RMP,RLQ,RMQ,T1,T2)
C-----------------------------------------------------------------------------
C     THIS SUBROUTINE ASSEMBLES MATRICES T1 AND T2 FOR A GIVEN MEMBER
C-----------------------------------------------------------------------------
      DIMENSION RLP(NM),RMP(NM),RLQ(NM),RMQ(NM),
     *          T1(2,2),T2(2,2)
      T1(1,1)=-RLP(I)
      T1(1,2)=-RMP(I)
      T1(2,1)=-RLQ(I)
      T1(2,2)=-RMQ(I)
      T2(1,1)=RLP(I)
      T2(1,2)=RMP(I)
      T2(2,1)=RLQ(I)
      T2(2,2)=RMQ(I)
      RETURN
      END
C-------------------------------------------------------------------------------
      SUBROUTINE ASSAA(NM,I,RL0,U,V,E,AA)
C-------------------------------------------------------------------------------
C     THIS SUBROUTINE ASSEMBLES MATRIX AA FOR A GIVEN MEMBER
C-------------------------------------------------------------------------------
      DIMENSION RL0(NM),U(NM),V(NM),E(NM),AA(1,2)
      DEN=RL0(I)+E(I)
      AA(1,1)=(RL0(I)+U(I))/DEN
      AA(1,2)=V(I)/DEN
      RETURN
      END
C-------------------------------------------------------------------------------
      SUBROUTINE ASSD(NM,I,RL0,U,V,E,P,D)
C-------------------------------------------------------------------------------
C     THIS SUBROUTINE ASSEMBLES MATRIX D FOR A GIVEN MEMBER
C------------------------------------------------------------------------------
      DIMENSION RL0(NM),U(NM),V(NM),E(NM),P(NM),D(2,2)
      DEN=RL0(I)+E(I)
      DEN=DEN*DEN*DEN
      D(1,1)=P(I)*V(I)*V(I)/DEN
      D(1,2)=-P(I)*V(I)*(RL0(I)+U(I))/DEN
      D(2,1)=D(1,2)
      DNU=RL0(I)+U(I)
      DNU=DNU*DNU
      D(2,2)=P(I)*DNU/DEN
      RETURN
      END
C------------------------------------------------------------------------------
      SUBROUTINE MADD(N,M,A,B,C)
C-------------------------------------------------------------------------------
C     THIS SUBROUTINE ADDS MATRICES A(NXM) AND B(NXM) AND PUTS THE RESULT
C     IN MATRIX C
C------------------------------------------------------------------------------
      DIMENSION A(N,M),B(N,M),C(N,M)
      DO 10 I=1,N
      DO 10 J=1,M
   10 C(I,J)=A(I,J)+B(I,J)
      RETURN
      END
C-----------------------------------------------------------------------------
      SUBROUTINE MMULT(N,M,L,A,B,C)
C------------------------------------------------------------------------------
C     THIS SUBROUTINE MULTIPLIES MATRIX A(NXM) TO B(MXL) AND PUTS THE RESULT
C     IN MATRIX C(NXL)
C------------------------------------------------------------------------------
      DIMENSION A(N,M),B(M,L),C(N,L)
      DO 10 I=1,N
      DO 10 J=1,L
      C(I,J)=0.0
      DO 10 K=1,M
   10 C(I,J)=C(I,J)+A(I,K)*B(K,J)
      RETURN
      END
C------------------------------------------------------------------------------
      SUBROUTINE MTRAN(N,M,A,B)
C------------------------------------------------------------------------------
C     THIS SUBROUTINE TRANSPOSES A MATRIX A(NXM) AND PUTS THE RESULT IN B(MXN)
C------------------------------------------------------------------------------
      DIMENSION A(N,M),B(M,N)
      DO 10 I=1,N
      DO 10 J=1,M
   10 B(J,I)=A(I,J)
      RETURN
      END
C-------------------------------------------------------------------------------
      SUBROUTINE MSMULT(N,M,A,B)
C-------------------------------------------------------------------------------
C     THIS SUBROUTINE MULTIPLIES A MATRIX A(NXM) BY A SCALAR AND PUTS
C     THE RESULT IN A(NXM)
C-------------------------------------------------------------------------------
      DIMENSION A(N,M)
      DO 10 I=1,N
      DO 10 J=1,M
   10 A(I,J)=B*A(I,J)
      RETURN
      END
C-------------------------------------------------------------------------------
      SUBROUTINE GE(N,A,B,X,ICOL)
C-------------------------------------------------------------------------------
C     THIS SUBROUTINE IS USED TO SOLVE LINEAR SIMULTANEOUS EQUATIONS
C     Ax=b USING GAUSS ELIMINATION METHOD
C-------------------------------------------------------------------------------
      DIMENSION A(N,N),B(N),X(N),ICOL(N)
C-    INITIALIZE ICOL
      DO 5 K=1,N
    5 ICOL(K)=K
C-    FOWARD ELIMINATION
      DO 30 K=1,N-1
      CALL SPIV(A,B,N,K,ICOL)
      DO 20 I=K+1,N
      Z=A(I,K)
      DO 10 J=K,N
   10 A(I,J)=A(I,J)-A(K,J)*Z
   20 B(I)=B(I)-B(K)*Z
   30 CONTINUE
C-    BACKSUBSTITUTION
      X(N)=B(N)/A(N,N)
      DO 50 L=1,N-1
      K=N-L
      SUM=B(K)
      DO 40 J=K+1,N
   40 SUM=SUM-X(J)*A(K,J)
   50 X(K)=SUM
C-    UNDO COLUMN REARRANGEMENT
      DO 60 J=1,N
      ITRUE=ICOL(J)
   60 B(ITRUE)=X(J)
      DO 70 J=1,N
   70 X(J)=B(J)
      RETURN
      END
C-----------------------------------------------------------------------------
      SUBROUTINE SPIV(A,Y,N,K,ICOL)
C-----------------------------------------------------------------------------
C     THIS SUBROUTINE IS USED FOR TOTAL PIVOTING OF Ax=b
C----------------------------------------------------------------------------
      DIMENSION A(N,N),Y(N),ICOL(N)
      IF(K.GE.N) RETURN
      ABSMX=0.0
      IMAX=K
      JMAX=K
      DO 10 J=K,N
      DO 10 I=K,N
      ABSA=ABS(A(I,J))
      IF(ABSA.GT.ABSMX) THEN
      ABSMX=ABSA
      IMAX=I
      JMAX=J
      END IF
   10 CONTINUE
C-    SWITCH ROWS K AND IMAX IN A,Y
      DO 20 J=1,N
      TEMP=A(K,J)
      A(K,J)=A(IMAX,J)
   20 A(IMAX,J)=TEMP
      TEMP=Y(K)
      Y(K)=Y(IMAX)
      Y(IMAX)=TEMP
C-    SWITCH COLUMNS K,JMAX IN A,ICOL
      DO 30 I=1,N
      TEMP=A(I,K)
      A(I,K)=A(I,JMAX)
   30 A(I,JMAX)=TEMP
      IT=ICOL(K)
      ICOL(K)=ICOL(JMAX)
      ICOL(JMAX)=IT
C-    SCALE ROW K
      Z=A(K,K)
      DO 40 J=K,N
   40 A(K,J)=A(K,J)/Z
      Y(K)=Y(K)/Z
      RETURN
      END
C---------------------------------------------------------------------------


