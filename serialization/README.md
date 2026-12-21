# Блок «Сериализация»

Только пакет `base` (+ `directory` для тестов). Файлы читаются и пишутся в UTF-8.

## Сборка и тесты

    cabal build all
    cabal test

## Часть 1: show / read

    cabal run write-show -- person_show.txt     # p1 -> файл (show)
    cabal run read-show  -- person_show.txt     # файл -> p2 (read), сравнение с p1

## Часть 2: три строки «поле = значение»

    cabal run write-fields -- person_fields.txt
    cabal run read-fields  -- person_fields.txt
    cabal run read-fields  -- examples/person_fields.txt   # поля в другом порядке

Структура: тип Person, p1 и разбор формата — `src/Person.hs`; чтение/запись
в UTF-8 — `src/FileIO.hs`; четыре утилиты с `main` — `app/`; автотесты — `test/Spec.hs`.
