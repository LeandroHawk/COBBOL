       IDENTIFICATION DIVISION.
       PROGRAM-ID. Salario.
       AUTHOR. LEANDRO FELIX.
       DATE-WRITTEN. 08-20-2025.
       INSTALLATION. IFSP-SANTOS.
       SECURITY. PROGRAMA EXEMPLO DE COBOL CALCULAR SALARIO BRUTO E IRRF.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SOURCE-COMPUTER. IBM-PC-AT-486-DX2-66-MHZ.
       OBJECT-COMPUTER. IBM-PC-AT-486-DX2-66-MHZ.
       SPECIAL-NAMES.
           DECIMAL-POINT IS COMMA.

       DATA DIVISION.
              WORKING-STORAGE SECTION.
       77 HORASTRABALHADAS        PIC 9(03)V9 VALUE ZEROS.
       77 VALORDAHORA             PIC 9(03)V99 VALUE ZEROS.
       77 SALARIO                 PIC 9(05)V99 VALUE ZEROS.
       77 IRRF                    PIC 9(05)V99 VALUE ZEROS.
       77 CONST_075               PIC 9V999 VALUE 0,075.
       77 CONST_15                PIC 9V999 VALUE 0,15.
       77 CONST_225               PIC 9V999 VALUE 0,225.
       77 CONST_275               PIC 9V999 VALUE 0,275.
       77 MASCARA                 PIC Z(5),99.
       77 MASCARA_IRRF            PIC Z(5),99.

       PROCEDURE DIVISION.
       INICIO.
           DISPLAY "Digite a quantidade de horas trabalhadas: ".
           ACCEPT HORASTRABALHADAS.

           DISPLAY "Digite o valor da sua hora (ex: 5,25): ".
           ACCEPT VALORDAHORA.

           COMPUTE SALARIO = HORASTRABALHADAS * VALORDAHORA.

                      IF SALARIO <= 1903,98
               MOVE 0 TO IRRF
           ELSE
               IF SALARIO <= 2826,65
                   COMPUTE IRRF = (SALARIO * CONST_075) - 142,80
               ELSE
                   IF SALARIO <= 3751,05
                       COMPUTE IRRF = (SALARIO * CONST_15) - 354,80
                   ELSE
                       IF SALARIO <= 4664,68
                           COMPUTE IRRF = (SALARIO * CONST_225) - 636,13
                       ELSE
                           COMPUTE IRRF = (SALARIO * CONST_275) - 869,36
                       END-IF
                   END-IF
               END-IF
           END-IF.

           IF IRRF < 0 THEN
               MOVE 0 TO IRRF
           END-IF.

           MOVE SALARIO TO MASCARA.
           MOVE IRRF TO MASCARA_IRRF.

           DISPLAY "O SALARIO BRUTO É: " MASCARA.
           DISPLAY "O IRRF RETIDO É: " MASCARA_IRRF.

           STOP RUN.
