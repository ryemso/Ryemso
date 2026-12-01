# 김동현 | Data / Product Analyst

```text
┌─ ~/data-lab
│
├─ asking better questions
├─ testing assumptions
├─ building stronger evidence
│
└─ still iterating_
```

실제 서비스 사용자 행동 로그를 기반으로 **지표를 정의하고, 데이터 원천을 검증하고, 분석 결과를 제품·사업 의사결정으로 연결하는 데이터 분석가**를 지향합니다.

ML/DL 프로젝트 경험도 보유하고 있지만, 현재 가장 자신 있게 설명할 수 있는 대표 경험은 **실제 서비스 로그를 다룬 Product Analytics 업무**입니다.

- **Product Analytics**: SQL, Python, MongoDB, Amplitude, Tableau
- **Data Validation**: 지표 정의 · Unique User 기준 · 원천 데이터 검증 · 분석 단위 점검
- **ML / DL**: Scikit-learn, XGBoost, LightGBM, CatBoost, TensorFlow/Keras
- **Focus**: Raw Logs → Metric Definition → Validation → Analysis → Decision Support

## Representative Experience

### [DARE · Product Analytics Internship](./case-studies/product-analytics-internship/README.md)

실제 서비스의 사용자 행동·추천·결제·초대 로그를 다루며 **지표 정의 → 데이터 검증 → 분석 → 의사결정 지원**까지 수행했습니다.

단순히 쿼리 결과를 전달하는 것이 아니라:

- 동일한 이름의 지표라도 **이벤트·기간·Unique User 기준을 먼저 정의**
- 운영 맥락과 맞지 않는 값은 **원천 데이터와 필드 의미를 다시 검증**
- Active User, Profile Completeness, Referral, Payment, Like/Chat Request 등 **사용자 단위 지표 설계**
- 추천 로그를 사용자 단위로 재구성해 **노출 편중과 후보군 커버리지 점검**
- Amplitude에서 **Retention / Cohort / Rolling Window** 분석
- UI 기본 aggregation과 맞지 않는 지표는 **MongoDB → Python/Pandas 계산 구조**로 보완 검토

회사 데이터, 내부 식별자, 운영 수치와 내부 쿼리는 공개하지 않고, 분석 구조와 문제 해결 방식만 익명화해 정리했습니다.

**MongoDB Aggregation · Python · Pandas · Amplitude · Product Metrics · Data Validation**

> 대표 경험에서 가장 크게 배운 것은 **숫자를 만드는 것보다, 그 숫자가 어떤 데이터와 기준에서 만들어졌는지 설명할 수 있어야 한다**는 점입니다.

## Project & Repository Index

프로젝트 참여 형태와 기여도는 본인 확인 기준입니다. 개인 프로젝트 100%는 프로젝트 책임 범위를 뜻하며 AI 도구 없이 모든 코드를 독립 작성했다는 의미가 아닙니다. 팀 프로젝트 수치는 팀 전체 성과와 구분합니다.

### AI / ML Research
| 프로젝트 | 기간 | 참여 | 결과 |
|---|---|---|---|
| [선박 식별 AI](./case-studies/port-vessel-matching/README.md) | 2026.10.12–11.03 | 개인 100% | Public 0.8011 → 0.9357 |
| [한우 등급 예측](https://github.com/ryemso/hanwoo-grade-prediction) | 2026.06–06.26 | 개인 100% | Macro-F1 0.219 |
| [열수요 예측](https://github.com/ryemso/heat-demand-forecasting) | 2025.06–07 | 팀 30% | 팀 검증 RMSE 21.7 → 17.2 |
| [인지장애 경험 예측](https://github.com/ryemso/cognitive-impairment-prediction) | 2025.06–07 | 팀 50% | 팀 실험 Recall 0.72 → 0.78 |
| [LendingClub](https://github.com/ryemso/lendingclub-credit-risk) | 2025년 (상세 월 미확인) | 팀 20% | 팀 실험 XGBoost AUC 0.7163 |

### Data & Business Analytics
- [DARE 실무 사례](./case-studies/product-analytics-internship/README.md) — 2025.09, MongoDB·Python·Amplitude 사용자 행동 분석.
- [Olist](https://github.com/ryemso/olist-ecommerce-analytics) — 2025년(상세 월 미확인), 팀 20%, 고객 유지·판매자·배송 분석.
- [R 연봉 분석](./salary_analyz_new.R) — 개인 100%, 회귀·상관분석·KNN 학습. 분류 코드의 누수 검증 필요.
- [NASDAQ 텍스트 분석](./NASDAQ_cloud.R) — 개인 100%, R 기반 뉴스 빈도 분석 및 WordCloud.

### AI Agent, Automation & Data Collection
- [My Little Office](https://github.com/ryemso/my_little_office) — 2026.10 이후 기록, 개인 100%, Codex CLI·SQLite·MCP 기반 업무 배정·실행·승인. 최대 6개 작업 배정, 일부 모의 테스트.
- [Cat Hero](https://github.com/ryemso/cat_hero_boss_reward) — 2026.10 이후 기록, 개인 100%, OCR·Supabase 데이터 수집 및 정산, 33개 템플릿과 웹/Windows 형태.
- Binance Auto — 개인 100%, 비공개 연구 및 모의 운영 기록. 공개 API·5개 종목·3개 시간 프레임 기반 백테스트. 실거래 성과 없음.

### Application Development
- [The Liquidation of Penny](https://github.com/ryemso/The-Liquidation-of-Penny) — 2026.09 이후 기록, 개인 100%, 6개 챕터·29개 방, 이벤트 로깅 및 회귀 테스트.
- [Tableau 카드 게임](https://github.com/ryemso/tableau-cardgame) · [Hidden Word Game](https://github.com/ryemso/hidden-word-game) · [숫자 순서 기억 게임](https://github.com/ryemso/number-sequence-memory-game) — 비공개 저장소(접근 권한 필요), 팀 프로젝트, 사용자 보고 기여도 100%(담당 범위 추가 확인 필요).

### Learning & Repository Infrastructure
- [코딩테스트](https://github.com/ryemso/code_test) — 비공개 저장소(접근 권한 필요), Python 알고리즘 및 프로그래머스 Lv.4 SQL 재귀 CTE 풀이. 확인된 풀이 파일 Python 90개, SQL 1개.
- [학습 기록](./learning-notes/) — Databricks·Spark·RAG·Context Engineering 개념 학습.
- [Portpolio](https://github.com/ryemso/Portpolio) — 직무별 포트폴리오, 공통 프로젝트 정보, 온라인 이력서.
- R 저장소 — 현재 비공개 및 비어 있음. 기존 R 실습은 이 프로필 저장소에 보존.

[전체 프로젝트 카테고리 탐색](https://ryemso.github.io/Portpolio/#archive)

## How I Work

```text
Problem / Business Question
        ↓
Metric Definition
        ↓
Data Source Validation
        ↓
Analysis / Modeling
        ↓
Result Verification
        ↓
Decision Support
```

프로젝트를 완료했다는 사실보다 **다른 사람이 문제 정의, 데이터, 실험, 결과를 다시 따라갈 수 있는 상태**로 남기는 것을 중요하게 생각합니다.

## Learning Notes

- [2026-12-01 · Databricks, RAG & Context Engineering](./learning-notes/2026-12-01-databricks-rag.md) — 데이터 플랫폼 및 검색 증강 생성 구조 학습, 기존 Python·SQL·자동화·AI Agent 활용 경험과의 연결, 후속 실습 계획. 직접 구현·운영 경험과 구분하여 기록합니다.

## Portfolio

- [FDE / AI Agent & AX](https://ryemso.github.io/Portpolio/?ver=fde)
- [온라인 이력서](https://ryemso.github.io/Portpolio/resume/)

- [Product Data Analyst](https://ryemso.github.io/Portpolio/?ver=analyst)
- [AI / Machine Learning](https://ryemso.github.io/Portpolio/?ver=ai)
- [Business / Growth Analytics](https://ryemso.github.io/Portpolio/?ver=strategy)

## Contact

- GitHub: [github.com/ryemso](https://github.com/ryemso)
- LinkedIn: [동현 김](https://www.linkedin.com/in/%EB%8F%99%ED%98%84-%EA%B9%80-898ba4348)
- Email: qt0177@gmail.com
