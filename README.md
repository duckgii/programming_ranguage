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

## sbj3 · Common Lisp

- `hw4a.lisp`: 4-Queen 문제를 재귀 백트래킹으로 풉니다. 2차원 배열 대신 길이 4의 리스트를 쓰고, `i`번째 값 `j`가 `(i, j)`의 퀸을 뜻합니다. 같은 열과 대각선만 검사하고, 찾은 배치를 1부터 시작하는 번호로 출력합니다.
- `hw4b.lisp`: 숫자 8개짜리 테스트 리스트 두 개를 삽입 정렬하면서 단계마다 중간 결과를 출력합니다.
- `hw4.tex`: 보고서. `setq`가 전역 변수를 만든다는 걸 몰라 재귀 호출 뒤 인덱스 값이 바뀌었고, 그 때문에 대각선 충돌을 놓쳐 해가 2개가 아닌 4개로 나왔던 문제와 해결 과정을 적었습니다.

## hw6 · Prolog

- `hw5a.pl`: `sorting(List, X)`로 삽입 정렬을 하고, 원소를 하나 넣을 때마다 정렬된 리스트를 출력합니다.
- `hw5b.pl`: `n_queen(N, X)`로 N-Queen 해를 백트래킹으로 찾습니다. `;`를 누르면 다음 해를 보여 줍니다.

---

## 실행 가이드

아래 화면은 모두 Ubuntu(GitHub Actions 러너)에서 이 저장소를 그대로 받아 실제로 실행한 결과입니다. 순서대로 따라 하면 같은 결과가 나옵니다.

### 준비물

| 과제 | 필요한 도구 | Ubuntu | macOS (Homebrew) |
|:--|:--|:--|:--|
| sbj2 | C 컴파일러, make, lex, yacc | `sudo apt install build-essential flex bison` | `xcode-select --install` (lex, yacc 포함) |
| sbj3 | Common Lisp (SBCL) | `sudo apt install sbcl` | `brew install sbcl` |
| hw6 | SWI-Prolog | `sudo apt install swi-prolog-nox` | `brew install swi-prolog` |

설치가 끝났으면 버전을 확인합니다. 숫자는 달라도 괜찮고, `command not found`만 나오지 않으면 됩니다.

```bash
flex --version; bison --version | head -1; sbcl --version; swipl --version
```

<img src="https://github.com/user-attachments/assets/df0ac319-6107-4045-8fe4-fd99228ec525" width="760" alt="도구 버전 확인">

### 1단계. 코드 받기

```bash
git clone https://github.com/duckgii/programming_ranguage.git
cd programming_ranguage
ls sbj2 sbj3 hw6
```

<img src="https://github.com/user-attachments/assets/8c7a3bd7-27f1-4f5d-9f5d-5fa94c115957" width="760" alt="코드 받기">

폴더 세 개와 아래 파일들이 보이면 됩니다.

<img src="https://github.com/user-attachments/assets/d5e3ed85-50c8-4db1-9961-23274cb9769d" width="760" alt="폴더 구성">

### 2단계. sbj2 · C 코드 분석기 빌드

```bash
cd sbj2
make
```

`yacc`가 `y.tab.c`, `y.tab.h`를 만들고, `lex`가 `lex.yy.c`를 만든 뒤 둘을 컴파일해 `yacc`라는 실행 파일 하나로 묶습니다. 마지막 줄이 `cc -o yacc lex.yy.o y.tab.o`면 성공입니다.

<img src="https://github.com/user-attachments/assets/1f8771d6-3bc0-4a0f-b204-e8c359070dcb" width="760" alt="make 실행 결과">

### 3단계. sbj2 · 분석기 실행

분석할 C 파일을 표준 입력으로 넘깁니다. 저장소에 있는 `test.c`를 넣어 봅니다.

```bash
./yacc < test.c
```

<img src="https://github.com/user-attachments/assets/2caca7da-0544-4f0b-9019-481407429816" width="760" alt="분석 결과">

항목별 개수가 한 줄씩 나옵니다. 입력으로 넣은 `test.c`의 앞부분은 이렇게 생겼습니다. 주석 안의 선언과 `#include`는 세지 않습니다.

<img src="https://github.com/user-attachments/assets/d247f9b2-3905-47ed-b8d4-307998602943" width="760" alt="test.c 앞부분">

다른 C 파일도 같은 방법으로 넣어 볼 수 있습니다(`./yacc < 내파일.c`). 다 봤으면 생성 파일을 지웁니다.

```bash
make fclean
cd ..
```

<img src="https://github.com/user-attachments/assets/55ff2ed6-a1bd-4870-b17f-e60bf8bc7d02" width="760" alt="make fclean">

> 보고서 PDF는 `make pdf`(pdflatex 필요)로 다시 만들 수 있지만, 이미 만든 `hw3.pdf`가 저장소에 있어서 바로 열어 보면 됩니다.

### 4단계. sbj3 · Common Lisp 4-Queen

```bash
cd sbj3
sbcl --script hw4a.lisp
```

4×4 판에 퀸 4개를 놓는 해 2개가 나옵니다. 숫자는 1행부터 4행까지 각 행에서 퀸이 놓인 열 번호입니다.

<img src="https://github.com/user-attachments/assets/efeff5f1-12e5-47da-8a66-c13a605a971f" width="760" alt="4-Queen 결과">

> SBCL은 실행 전에 `undefined variable` 경고를 여러 줄 출력합니다. 코드가 `setq`로 전역 변수를 바로 만들기 때문이고, 결과에는 영향이 없습니다. 위 화면에서는 경고 부분을 줄였습니다. 실제로는 아래처럼 보이며, 경고 없이 결과만 보고 싶으면 `sbcl --script hw4a.lisp 2>/dev/null`로 실행하면 됩니다.
>
> <img src="https://github.com/user-attachments/assets/8540f2db-5125-4dc5-8189-27c6685594ff" width="760" alt="SBCL 경고 예시">

### 5단계. sbj3 · Common Lisp 삽입 정렬

```bash
sbcl --script hw4b.lisp
cd ..
```

테스트 리스트 두 개(TC1, TC2)를 차례로 정렬하면서 `step 1`부터 `step 7`까지 리스트가 어떻게 바뀌는지 보여 주고, 마지막에 `finish`로 정렬 결과를 출력합니다.

<img src="https://github.com/user-attachments/assets/4949940e-8b14-4d68-8ea6-ccd26c1e5db4" width="760" alt="Lisp 삽입 정렬 결과">

### 6단계. hw6 · Prolog 삽입 정렬

Prolog는 대화형으로 실행합니다. 파일을 불러온 채로 `?-` 프롬프트가 뜨면 질의를 입력하고 Enter를 누릅니다. 질의 끝의 마침표(`.`)를 빼먹지 않게 주의합니다.

```bash
cd hw6
swipl -s hw5a.pl
```
```prolog
?- sorting([11, 33, 23, 45, 13, 25, 8, 135], X).
?- halt.
```

원소를 하나씩 넣을 때마다 정렬된 리스트가 한 줄씩 나오고, 마지막 줄의 `X`가 최종 결과입니다. `halt.`로 종료합니다.

<img src="https://github.com/user-attachments/assets/72473f0d-6817-4775-af42-b8fefd9b2ac1" width="760" alt="Prolog 삽입 정렬">

### 7단계. hw6 · Prolog N-Queen

```bash
swipl -s hw5b.pl
```
```prolog
?- n_queen(4, X).
```

첫 번째 해가 나오면 `;`를 눌러 다음 해를 봅니다. 해가 더 없으면 `false.`가 나옵니다. 중간에 그만 보려면 `;` 대신 `.`를 누릅니다. `halt.`로 종료합니다.

<img src="https://github.com/user-attachments/assets/155d429d-528c-4ac0-be95-3987ed43f009" width="760" alt="Prolog N-Queen">

### 자주 나는 문제

실제로 실행하면서 본 메시지입니다. 둘 다 결과에는 영향이 없습니다.

| 메시지 | 이유와 대처 |
|:--|:--|
| `sbcl --script` 실행 시 `caught WARNING: undefined variable` | `setq`로 선언 없이 전역 변수를 만들어서 나오는 경고입니다. 결과는 경고 아래에 나옵니다. 숨기려면 뒤에 `2>/dev/null`을 붙입니다. |
| `swipl -s hw5b.pl` 실행 시 `Singleton variables` | 규칙 안에서 한 번만 쓰인 변수가 있다는 안내입니다. 질의는 그대로 입력하면 됩니다. |

## 파일 구조

```
sbj2/   hw3.l, hw3.y, Makefile, test.c, hw3.tex, hw3.pdf
sbj3/   hw4a.lisp, hw4b.lisp, hw4.tex
hw6/    hw5a.pl, hw5b.pl, Readme.md (실행 메모)
```
