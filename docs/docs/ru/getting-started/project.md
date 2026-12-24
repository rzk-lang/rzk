# Настройка проекта

Перечислите исходные файлы в `rzk.yaml` в порядке зависимостей. Например, если файлы в `proofs/` используют определения из `base.rzk`, укажите `base.rzk` первым.

```yaml
include:
  - base.rzk
  - proofs/*.rzk
```

Rzk обрабатывает шаблоны по порядку и сортирует файлы, подходящие под каждый шаблон, по пути к файлу. Относительные пути отсчитываются от каталога с файлом проекта.

В этом каталоге выполните `rzk typecheck` или `rzk format --check`. Чтобы выбрать другой файл проекта или запустить команду из другого каталога, укажите `--rzk-yaml` без списка исходных файлов.

```sh
rzk typecheck --rzk-yaml=examples/rzk.yaml
rzk format --check --rzk-yaml=examples/rzk.yaml
```

См. также [шаблон проекта](https://github.com/rzk-lang/rzk-project-template) и [sHoTT](https://github.com/rzk-lang/sHoTT) как пример проекта с генерируемой документацией.
