# Port Problem Solving · 선박 식별 AI Case Study

2026 항만 문제해결 AI 공모전에서 **표기가 다른 항만 기록을 표준 선박 카탈로그 ID와 연결하는 entity matching 문제**를 해결한 과정을 공개 가능한 범위에서 정리했습니다.

> 원천 데이터, 비공개 Test, 제출 ZIP, 대용량 모델/벡터, 내부 실험 산출물은 공개하지 않습니다. 아래에는 문제 구조, 검증 원칙, 모델링 방향과 공식 Public 기록만 정리합니다.

## Result

- 초기 Public: **0.8011373023**
- 최종 최고 Public: **0.9357018527**
- 최고 제출 서버 시간: **3분 06초**
- 대회 종료 전 확인한 Public 순위 스냅샷: **470팀 중 206위**
- Private 점수와 최종 확정 순위는 공개 저장소 기준 미확인

## Problem

동일한 선박이 항만 기록에서는 한글·영문·오탈자·축약·발음 차이·숫자 표기 차이 등 다양한 형태로 나타났습니다.

단순 문자열 유사도만으로는 서로 비슷한 여러 후보를 구분하기 어려워 다음 구조로 문제를 분해했습니다.

```text
Raw vessel record
    ↓
Normalization / exact mapping
    ↓
Candidate retrieval
    ↓
String · phonetic · metadata · embedding features
    ↓
Candidate reranking
    ↓
Canonical vessel ID
```

## What I Changed

### 1. Candidate generation

- 문자 n-gram / fuzzy matching
- 로마숫자, No., 제·호 등 표기 정규화
- 발음 기반 후보
- 선박 메타데이터
- E5 임베딩 기반 유사도

### 2. Candidate reranking

후보가 정답 목록 안에 있어도 1위를 잘못 고르는 경우가 많아 **후보 생성과 최종 선택을 분리**했습니다.

- LightGBM Ranker
- CatBoost ranking
- 후보 간 상대 점수와 margin
- 역방향 특징
- hard example 가중 및 pairwise 실험

### 3. Validation

실험 성능보다 **누수 없는 검증 구조**를 우선했습니다.

- 원본과 그 합성 변형을 같은 그룹으로 묶어 분리
- 동일 원본에서 생성된 레코드를 정답 검색에 사용하지 않음
- Test 행끼리 정보를 공유하는 방식은 최종 제출에서 사용하지 않음
- 로컬 Dev와 Public 결과가 다를 때 둘 다 기록하고 원인을 단정하지 않음

## Iteration

Public 기준으로 주요 개선 흐름은 다음과 같습니다.

```text
0.8011
→ 0.8839  (후보 경쟁 / 앙상블)
→ 0.8997  (E5)
→ 0.9234  (E5 + inverse features)
→ 0.9311  (pairwise reranking)
→ 0.9357  (structural non-Hangul reranking)
```

모든 중간 실험이 개선된 것은 아니었습니다. 성능이 떨어지거나 동률이었던 실험도 보존하고, 최고 모델을 계속 유지한 상태에서 challenger를 비교했습니다.

## What This Project Demonstrates

- noisy text entity matching 문제 정의
- retrieval과 reranking 분리
- 문자열·발음·메타데이터·임베딩의 결합
- ranking / pairwise hard-negative 실험
- leakage-aware group validation
- Public 결과와 로컬 검증 차이에 대한 보수적 해석
- 실패 실험과 제출 이력까지 포함한 재현 가능한 실험 관리

## Tech Stack

**Python · LightGBM · CatBoost · E5 Embedding · RapidFuzz · Ranking · Entity Matching**
