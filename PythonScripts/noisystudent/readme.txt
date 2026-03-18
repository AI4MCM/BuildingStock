split.py를 통해 트레이닝데이터를 A,B로 구분하고 make_9999.py를 실행해 B구역만 일정비율 오염(일정부분 픽셀 -9999로 만듬)
teacher.py를 실행해 오염되지 않은 A 데이터를 학습하고, inference _teacher.py로 B 구역의 오염된 부분을 추론
student.py를 실행해 오염되지 않은 A 데이터 + teacher 가 추론해서 na 값 보완한 B 데이터 를 학습
infer_student.py 로 최종 추론값 출력
