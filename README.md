<div align="center">

# programming_ranguage

**홍익대학교 3학년 1학기 프로그래밍 언어론 과제 모음 (Lex/Yacc, Common Lisp, Prolog)**

![C](https://img.shields.io/badge/C-A8B9CC?style=flat-square&logo=c&logoColor=black)
![Lex/Yacc](https://img.shields.io/badge/Lex_%2F_Yacc-555555?style=flat-square)
![Common Lisp](https://img.shields.io/badge/Common_Lisp-3FB68B?style=flat-square&logo=commonlisp&logoColor=white)
![Prolog](https://img.shields.io/badge/Prolog-E61B23?style=flat-square)
![LaTeX](https://img.shields.io/badge/LaTeX-008080?style=flat-square&logo=latex&logoColor=white)

</div>

> 2025년 5월에 한 과제입니다. Lisp와 Prolog 과제에서는 N-Queen과 삽입 정렬을 각 언어로 풀었고, Yacc와 Lisp 과제 보고서는 LaTeX로 썼습니다.

## 과제 목록

| 폴더 | 과제 | 언어 | 내용 |
|:--|:--|:--|:--|
| [`sbj2`](./sbj2) | 과제 2 · Yacc | C, Lex, Yacc | ANSI C 문법으로 C 소스를 파싱해 요소별 개수를 세는 분석기 |
| [`sbj3`](./sbj3) | 과제 4 · Lisp | Common Lisp | 4-Queen 백트래킹, 삽입 정렬 |
| [`hw6`](./hw6) | Prolog 실습 | Prolog | 삽입 정렬, N-Queen 백트래킹 |

## sbj2 · Lex/Yacc로 만든 C 코드 분석기

C 소스를 입력하면 함수 호출, 연산자, `int`, `char`, 포인터, 배열, 조건문, 반복문, `return`이 각각 몇 번 나오는지 출력합니다.

- `hw3.l` (어휘 분석): 주석과 `#include` 줄은 토큰을 만들지 않고 건너뜁니다. `#define`과 `typedef`로 만든 이름은 심볼 테이블에 저장해 이후 자료형 이름으로 인식합니다. 구조체 `typedef`는 중괄호 짝을 세서 선언의 시작과 끝을 구분합니다.
- `hw3.y` (구문 분석): ANSI C Grammar를 바탕으로, 선언과 문장이 섞여 나올 수 있도록 `compound_list` 규칙을 새로 만들었습니다(기존 문법은 선언이 블록 앞에만 올 수 있음). 문법 규칙의 액션에서 항목별 카운터를 올립니다. 다차원 배열을 한 번만 세는 플래그와, 포인터 변수와 일반 변수를 구분하는 플래그를 따로 둡니다.
- `test.c`: 함수 포인터, 다차원 배열, 포인터 배열, `typedef`, `union`, `else if` 등을 섞은 테스트 입력입니다.

```bash
cd sbj2
make              # lex, yacc로 소스 생성 후 ./yacc 실행 파일 빌드
./yacc < test.c   # function, operator, int, char, pointer, array, selection, loop, return 개수 출력
make pdf          # 보고서 hw3.tex를 hw3.pdf로 빌드
```

## sbj3 · Common Lisp

- `hw4a.lisp`: 4-Queen 문제를 재귀 백트래킹으로 풉니다. 2차원 배열 대신 길이 4의 리스트를 쓰고, `i`번째 값 `j`가 `(i, j)`의 퀸을 뜻합니다. 같은 열과 대각선만 검사하고, 찾은 배치를 1부터 시작하는 번호로 출력합니다.
- `hw4b.lisp`: 숫자 8개짜리 테스트 리스트 두 개를 삽입 정렬하면서 단계마다 중간 결과를 출력합니다.
- `hw4.tex`: 보고서. `setq`가 전역 변수를 만든다는 걸 몰라 재귀 호출 뒤 인덱스 값이 바뀌었고, 그 때문에 대각선 충돌을 놓쳐 해가 2개가 아닌 4개로 나왔던 문제와 해결 과정을 적었습니다.

## hw6 · Prolog

- `hw5a.pl`: `sorting(List, X)`로 삽입 정렬을 하고, 원소를 하나 넣을 때마다 정렬된 리스트를 출력합니다.
- `hw5b.pl`: `n_queen(N, X)`로 N-Queen 해를 백트래킹으로 찾습니다. `;`를 누르면 다음 해를 보여 줍니다.

```prolog
% swipl -s hw5a.pl
?- sorting([11, 33, 23, 45, 13, 25, 8, 135], X).

% swipl -s hw5b.pl
?- n_queen(4, X).
```

## 파일 구조

```
sbj2/   hw3.l, hw3.y, Makefile, test.c, hw3.tex, hw3.pdf
sbj3/   hw4a.lisp, hw4b.lisp, hw4.tex
hw6/    hw5a.pl, hw5b.pl, Readme.md (실행 메모)
```
