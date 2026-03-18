# `bdmi-r` Environment Notes

재현용으로는 `yaml`을 보내는 게 표준입니다.

- 보통 공유용: [bdmi-r_environment.yml](/Users/parkseongjun/BDMI/BuildingMI/envs/bdmi-r_environment.yml)
- 버전 맞춤용: [bdmi-r_environment_pinned.yml](/Users/parkseongjun/BDMI/BuildingMI/envs/bdmi-r_environment_pinned.yml)

`bdmi-r_environment.yml`은 `micromamba env export -n bdmi-r --from-history` 기준의 `portable` 환경 파일입니다. 즉, 다른 macOS/conda-forge 환경에서도 비교적 잘 재현되도록 직접 설치한 핵심 패키지만 담았습니다.

반대로 `bdmi-r_environment_pinned.yml`은 실제로 중요한 공간/분석 패키지 버전을 고정한 파일입니다. `sf`, `gdal`, `geos`, `proj` 차이를 줄이고 싶으면 이 파일을 먼저 보내는 게 맞습니다.

## 권장 전달 방식

박사님께는 아래 두 가지를 같이 보내는 게 가장 실용적입니다.

1. `envs/bdmi-r_environment_pinned.yml`
2. `envs/bdmi-r_environment_notes.md`

환경 호환성이 더 중요하고 설치 성공률을 우선하면:

1. `envs/bdmi-r_environment.yml`
2. 이 메모 파일

## 생성 명령

```bash
micromamba create -n bdmi-r -f envs/bdmi-r_environment_pinned.yml
micromamba activate bdmi-r
```

## 현재 내 환경의 핵심 버전

- `r-base 4.3.3`
- `python 3.13.5`
- `r-sf 1.0_19`
- `gdal 3.10.0`
- `geos 3.13.0`
- `proj 9.5.1`
- `arrow-cpp 13.0.0`
- `r-arrow 13.0.0`
- `r-terra 1.8_5`
- `r-openxlsx 4.2.8`
- `r-readxl 1.4.5`
- `r-dplyr 1.1.4`
- `r-stringr 1.5.1`
- `r-data.table 1.17.8`
- `r-foreach 1.5.2`
- `r-dosnow 1.0.20`
- `r-plotly 4.11.0`
- `r-mice 3.17.0`
- `r-ggplot2 3.5.2`
- `r-tidyverse 2.0.0`
- `r-s2 1.1.7`
- `r-units 0.8_7`
- `udunits2 2.2.28`

## 메모

- `yaml`은 표준 공유 형식입니다.
- 제가 처음 만든 `bdmi-r_environment.yml`은 portable 목적이라 버전이 일부 생략되어 있었습니다.
- 버전 차이를 의심하는 현재 상황에서는 `bdmi-r_environment_pinned.yml`을 보내는 게 더 적절합니다.
- 만약 `osx-arm64`에서 완전히 같은 빌드까지 맞춰야 하면, `yaml`보다 `explicit spec`가 더 정확합니다.
