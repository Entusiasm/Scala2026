import scala.io.StdIn

// ======================== Блок 0: Инфраструктура монад ========================

// Трейт монады: определяет основные операции для любой монады
trait Monad[M[_]]:
  // Помещает значение в контекст монады
  def pure[A](a: A): M[A]
  // Связывает монадическое значение с функцией, возвращающей монаду
  def flatMap[A, B](ma: M[A])(f: A => M[B]): M[B]
  // map можно выразить через pure и flatMap (реализация по умолчанию)
  def map[A, B](ma: M[A])(f: A => B): M[B] = flatMap(ma)(a => pure(f(a)))

// === Reader монада ===
// Позволяет читать окружение (конфигурацию) без явной передачи параметров
case class Reader[E, A](run: E => A)

object Reader:
  def pure[E, A](a: A): Reader[E, A] = Reader(_ => a)
  def ask[E]: Reader[E, E] = Reader(identity)
  // Экземпляр монады для Reader (синтаксис [X] =>> Reader[E, X] - лямбда-тип в Scala 3)
  given readerMonad[E]: Monad[[X] =>> Reader[E, X]] with
    def pure[A](a: A): Reader[E, A] = Reader.pure(a)
    def flatMap[A, B](ma: Reader[E, A])(f: A => Reader[E, B]): Reader[E, B] =
      Reader(e => f(ma.run(e)).run(e))

// === Writer монада ===
// Позволяет накапливать лог (сообщения) параллельно с вычислением
case class Writer[L, A](value: A, log: L):
  def map[B](f: A => B): Writer[L, B] = Writer(f(value), log)
  def flatMap[B](f: A => Writer[L, B])(using L: Monoid[L]): Writer[L, B] =
    val wb = f(value)
    Writer(wb.value, L.combine(log, wb.log))
  def run: (L, A) = (log, value)   // удобный метод для получения лога и значения

// Моноид для объединения логов
trait Monoid[L]:
  def empty: L
  def combine(a: L, b: L): L

// Конкретный моноид для Vector[String] — используем вектор для эффективного добавления
object VectorMonoid extends Monoid[Vector[String]]:
  def empty: Vector[String] = Vector.empty
  def combine(a: Vector[String], b: Vector[String]): Vector[String] = a ++ b

object Writer:
  def pure[L, A](a: A)(using L: Monoid[L]): Writer[L, A] = Writer(a, L.empty)
  def tell[L](l: L): Writer[L, Unit] = Writer((), l)
  given writerMonad[L](using L: Monoid[L]): Monad[[X] =>> Writer[L, X]] with
    def pure[A](a: A): Writer[L, A] = Writer.pure(a)
    def flatMap[A, B](ma: Writer[L, A])(f: A => Writer[L, B]): Writer[L, B] = ma.flatMap(f)

// === State монада ===
// Моделирует изменение состояния, передавая его неявно через вычисления
case class State[S, A](run: S => (A, S)):
  def map[B](f: A => B): State[S, B] = State(s => { val (a, s1) = run(s); (f(a), s1) })
  def flatMap[B](f: A => State[S, B]): State[S, B] = State(s => { val (a, s1) = run(s); f(a).run(s1) })

object State:
  def pure[S, A](a: A): State[S, A] = State(s => (a, s))
  def get[S]: State[S, S] = State(s => (s, s))
  def set[S](s: S): State[S, Unit] = State(_ => ((), s))
  def modify[S](f: S => S): State[S, Unit] = State(s => ((), f(s)))
  given stateMonad[S]: Monad[[X] =>> State[S, X]] with
    def pure[A](a: A): State[S, A] = State.pure(a)
    def flatMap[A, B](ma: State[S, A])(f: A => State[S, B]): State[S, B] = ma.flatMap(f)

// === IO монада ===
// Откладывает выполнение побочных эффектов (ввод-вывод), позволяя описать программу как чистое значение
case class IO[A](run: () => A):
  def unsafeRun(): A = run()   // точка входа: выполнить эффект
  def map[B](f: A => B): IO[B] = IO(() => f(run()))
  def flatMap[B](f: A => IO[B]): IO[B] = IO(() => f(run()).run())

object IO:
  def pure[A](a: A): IO[A] = IO(() => a)
  // Используем автоматический apply от case-класса, поэтому дополнительный apply не нужен
  given ioMonad: Monad[IO] with
    def pure[A](a: A): IO[A] = IO.pure(a)
    def flatMap[A, B](ma: IO[A])(f: A => IO[B]): IO[B] = ma.flatMap(f)

// ======================== Предметная область (Фабрика игрушек) ========================

// Типы игрушек
sealed trait Product
case object TeddyBear extends Product  // Мишка
case object Doll extends Product       // Кукла
case object Car extends Product        // Машинка

// Типы материалов
sealed trait Material
case object Fabric extends Material    // Ткань
case object Wood extends Material      // Дерево
case object Plastic extends Material   // Пластик
case object Paint extends Material     // Краска

// Рецепт: сколько единиц каждого материала нужно для одной игрушки
case class Recipe(materials: Map[Material, Int])

// Окружение (конфигурация) для Reader
case class Config(
  recipes: Map[Product, Recipe],               // рецепты для каждого продукта
  materialCosts: Map[Material, Int],           // стоимость единицы материала (руб)
  shiftDuration: Int,                          // длительность смены в часах
  allowedDefectRate: Double,                  // допустимый процент брака (например, 10.0)
  actualDefectProbability: Double             // реальная вероятность брака (0..1)
)

// Состояние фабрики (State)
case class StateData(
  materials: Map[Material, Int],               // текущие запасы материалов
  finishedToys: Map[Product, Int],             // количество годных игрушек по видам
  defectiveToys: Map[Product, Int],            // количество бракованных игрушек по видам
  shiftHours: Int                              // сколько часов уже отработано в текущей смене
)

// Вспомогательная функция: объединение двух словарей с суммированием значений
def combineMaps[K](a: Map[K, Int], b: Map[K, Int]): Map[K, Int] =
  (a.keySet ++ b.keySet).map(k => k -> (a.getOrElse(k, 0) + b.getOrElse(k, 0))).toMap

// ======================== Функции с Reader (чтение конфигурации) ========================

// Получить рецепт продукта
def recipeOf(product: Product): Reader[Config, Recipe] =
  Reader(_.recipes(product))

// Вычислить стоимость производства заданного количества продукта
def productionCost(product: Product, quantity: Int): Reader[Config, Int] =
  Reader { config =>
    val recipe = config.recipes(product)
    val costPerUnit = recipe.materials.map { case (m, qty) =>
      config.materialCosts(m) * qty
    }.sum
    costPerUnit * quantity
  }

// Проверить, хватает ли материалов для производства
def canProduce(product: Product, quantity: Int, available: Map[Material, Int]): Reader[Config, Boolean] =
  Reader { config =>
    val recipe = config.recipes(product)
    recipe.materials.forall { case (m, need) =>
      available.getOrElse(m, 0) >= need * quantity
    }
  }

// Проверить, допустим ли текущий процент брака
def isDefectAllowed(currentDefectRate: Double): Reader[Config, Boolean] =
  Reader(_.allowedDefectRate >= currentDefectRate)

// ======================== Функции с Writer (логирование) ========================

// Запись о производстве
def logProduction(product: Product, quantity: Int, defectCount: Int, cost: Int): Writer[Vector[String], Unit] =
  Writer.tell(Vector(
    s"Производство: $quantity шт. товара $product",
    s"  - дефектных: $defectCount",
    s"  - стоимость: $cost руб.",
    s"  - брак составил ${defectCount.toDouble / quantity * 100}%"
  ))

// Запись о получении материалов
def logReceiveMaterial(materials: Map[Material, Int]): Writer[Vector[String], Unit] =
  Writer.tell(Vector(s"Получены материалы: ${materials.mkString(", ")}"))

// Запись об инспекции брака
def logInspection(defectRate: Double, allowed: Boolean): Writer[Vector[String], Unit] =
  val msg = if (allowed) s"Уровень брака $defectRate% в пределах нормы." else s"Уровень брака $defectRate% ПРЕВЫШАЕТ норму!"
  Writer.tell(Vector(s"Инспекция: $msg"))

// Запись о продвижении времени смены
def logShiftAdvance(prevHours: Int, newHours: Int, shiftEnded: Boolean): Writer[Vector[String], Unit] =
  val msg = s"Смена: $prevHours -> $newHours час(ов)"
  if (shiftEnded) Writer.tell(Vector(msg, "=== СМЕНА ЗАВЕРШЕНА ==="))
  else Writer.tell(Vector(msg))

// ======================== Переходы состояния (State) ========================

// Получить материалы (добавляем в склад)
def receiveMaterial(mats: Map[Material, Int]): State[StateData, Unit] =
  State.modify { s =>
    s.copy(materials = combineMaps(s.materials, mats))
  }

// Собрать партию игрушек (требует конфигурации, поэтому это обычная функция, а не State)
// Возвращает: (лог, новое состояние, результат: Right(годные, брак) или Left(ошибка))
def runAssembly(config: Config, state: StateData, product: Product, quantity: Int): (Vector[String], StateData, Either[String, (Int, Int)]) =
  val recipe = config.recipes(product)
  // Проверяем наличие материалов
  val enough = recipe.materials.forall { case (m, need) =>
    state.materials.getOrElse(m, 0) >= need * quantity
  }
  if (!enough) {
    val log = Vector(s"Не хватает материалов для $product в количестве $quantity")
    (log, state, Left("Недостаточно материалов"))
  } else {
    // Списываем материалы
    val newMats = recipe.materials.foldLeft(state.materials) { case (acc, (m, need)) =>
      acc.updated(m, acc(m) - need * quantity)
    }
    // Вычисляем количество бракованных (случайное, но детерминированное через вероятность)
    val defectCount = (quantity * config.actualDefectProbability).toInt
    val goodCount = quantity - defectCount
    // Обновляем склад готовых и бракованных игрушек
    val finished = combineMaps(state.finishedToys, Map(product -> goodCount))
    val defective = combineMaps(state.defectiveToys, Map(product -> defectCount))
    val newState = state.copy(materials = newMats, finishedToys = finished, defectiveToys = defective)
    val cost = productionCost(product, quantity).run(config)
    // Логируем производство
    val (log, _) = logProduction(product, quantity, defectCount, cost).run
    (log, newState, Right((goodCount, defectCount)))
  }

// Инспекция брака: вычисляет общий процент брака и проверяет, допустим ли он
def inspectBatch(state: StateData, config: Config): (Vector[String], Boolean) =
  val totalProduced = state.finishedToys.values.sum + state.defectiveToys.values.sum
  val totalDefective = state.defectiveToys.values.sum
  val defectRate = if (totalProduced == 0) 0.0 else totalDefective.toDouble / totalProduced * 100
  val allowed = isDefectAllowed(defectRate).run(config)
  val (log, _) = logInspection(defectRate, allowed).run
  (log, allowed)

// Переход к следующему часу смены. Если смена закончена, сбрасываем счётчик часов.
def advanceShift(state: StateData, config: Config): (Vector[String], StateData) =
  val newHours = state.shiftHours + 1
  val shiftEnded = newHours >= config.shiftDuration
  val finalHours = if (shiftEnded) 0 else newHours
  val (log, _) = logShiftAdvance(state.shiftHours, finalHours, shiftEnded).run
  (log, state.copy(shiftHours = finalHours))

// ======================== Сценарий IO (взаимодействие с пользователем) ========================

// Точка входа в программу (аннотация @main для Scala 3)
@main def main(): Unit =
  // Конфигурация (окружение)
  val config = Config(
    recipes = Map(
      TeddyBear -> Recipe(Map(Fabric -> 2, Paint -> 1)),
      Doll -> Recipe(Map(Fabric -> 3, Plastic -> 1, Paint -> 2)),
      Car -> Recipe(Map(Plastic -> 4, Wood -> 1, Paint -> 1))
    ),
    materialCosts = Map(Fabric -> 10, Wood -> 15, Plastic -> 5, Paint -> 3),
    shiftDuration = 8,
    allowedDefectRate = 10.0,       // 10% брака допустимо
    actualDefectProbability = 0.05  // 5% брака реально
  )

  // Начальное состояние
  var state = StateData(
    materials = Map(Fabric -> 50, Wood -> 20, Plastic -> 100, Paint -> 30),
    finishedToys = Map.empty,
    defectiveToys = Map.empty,
    shiftHours = 0
  )

  // Отображение текущего состояния на экран
  def printState(): Unit =
    println("\n=== ТЕКУЩЕЕ СОСТОЯНИЕ ===")
    println(s"Материалы: ${state.materials}")
    println(s"Готовые игрушки: ${state.finishedToys}")
    println(s"Брак: ${state.defectiveToys}")
    println(s"Часы смены: ${state.shiftHours}/${config.shiftDuration}")
    println("===========================\n")

  // Чтение выбора продукта от пользователя
  def readProduct(): Option[Product] =
    println("Выберите товар: 1 - Мишка, 2 - Кукла, 3 - Машинка")
    StdIn.readInt() match
      case 1 => Some(TeddyBear)
      case 2 => Some(Doll)
      case 3 => Some(Car)
      case _ => None

  // Чтение выбора материала от пользователя
  def readMaterial(): Option[Material] =
    println("Выберите материал: 1 - Ткань, 2 - Дерево, 3 - Пластик, 4 - Краска")
    StdIn.readInt() match
      case 1 => Some(Fabric)
      case 2 => Some(Wood)
      case 3 => Some(Plastic)
      case 4 => Some(Paint)
      case _ => None

  // Отображение меню
  def menu(): Unit =
    println("\n=== МЕНЮ ===")
    println("1 - Получить материалы")
    println("2 - Собрать партию игрушек")
    println("3 - Инспекция брака")
    println("4 - Перейти к следующему часу смены")
    println("5 - Показать состояние")
    println("0 - Выход")
    print("> ")

  var running = true
  while running do
    menu()
    StdIn.readInt() match
      case 1 =>   // Получить материалы
        readMaterial().foreach { mat =>
          print("Введите количество: ")
          val qty = StdIn.readInt()
          if qty > 0 then
            val mats = Map(mat -> qty)
            val (log, _) = logReceiveMaterial(mats).run
            log.foreach(println)
            state = receiveMaterial(mats).run(state)._2
            println("Материалы добавлены.")
        }

      case 2 =>   // Собрать партию
        readProduct() match
          case Some(product) =>
            print("Введите количество: ")
            val qty = StdIn.readInt()
            if qty > 0 then
              val (log, newState, result) = runAssembly(config, state, product, qty)
              log.foreach(println)
              result match
                case Right((good, defect)) =>
                  state = newState
                  println(s"Успешно произведено: $good шт. годных, $defect шт. бракованных.")
                case Left(err) => println(s"Ошибка: $err")
            else println("Количество должно быть положительным")
          case None => println("Неверный товар")

      case 3 =>   // Инспекция брака
        val (log, allowed) = inspectBatch(state, config)
        log.foreach(println)
        if !allowed then println("ВНИМАНИЕ: уровень брака превышает допустимый!")

      case 4 =>   // Следующий час смены
        val (log, newState) = advanceShift(state, config)
        log.foreach(println)
        state = newState
        if state.shiftHours == 0 && log.exists(_.contains("СМЕНА ЗАВЕРШЕНА")) then
          println("Смена окончена. Начните новую смену.")

      case 5 =>   // Показать состояние
        printState()

      case 0 =>   // Выход
        running = false
        println("До свидания!")

      case _ => println("Неверная команда")