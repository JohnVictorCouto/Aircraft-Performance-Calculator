# Aircraft Performace Calculator

Projeto em R para calcular métricas básicas de desempenho e simular o movimento longitudinal/vertical de uma aeronave como massa pontual. Todas as entradas, cálculos e saídas usam unidades SI: m, s, kg, N, m³ e unidades derivadas.

## Executar

É necessário ter R e o pacote `R6` instalado. Na pasta do projeto:

```r
install.packages("R6") # somente se R6 ainda não estiver instalado
source("main.R")
```

O programa imprime o relatório e grava `aircraft_performance_analysis.txt`.

Para rodar os testes:

```sh
Rscript tests/test_aircraft.R
```

## Organização do projeto

- `Atmosphere.r`: temperatura, pressão, densidade e velocidade do som por altitude, usando uma atmosfera padrão por camadas.
- `Aerodynamics.r`: `CL` em função do ângulo de ataque, limite de estol e polar parabólica de arrasto.
- `Engine.r`: empuxo e vazão mássica em função da densidade, velocidade e acelerador.
- `Aircraft.r`: componentes de massa, CG variável, forças e integração temporal RK4.
- `Mission.r`: alcance com reserva, subida, teto de serviço, curva coordenada e cenário de descida.
- `Reporter.r`: apresenta os dados de `Aircraft$getData()` e `Mission$analyze()` sem duplicar as equações.
- `main.R`: condições iniciais do exemplo.
- `tests/test_aircraft.R`: testes de fórmulas, validação e convergência da integração.

## Entradas e unidades

Todas as entradas usam SI. `weight_components` é um `data.frame` com `name`, `mass_kg` e `arm_m`, e precisa conter os componentes `aircraft_empty` e `fuel`.

| Entrada | Exemplo | Unidade | Significado |
|---|---:|---|---|
| `fuel_capacity_m3` | 3.785411784 | m³ | volume máximo do tanque |
| `fuel_density_kg_m3` | 800 | kg/m³ | densidade do combustível |
| `initial_fuel_fraction` | 0.9 | adimensional | fração do tanque abastecida no início |
| `weight_components` | tabela em `main.R` | kg, m | massas e braços dos componentes |
| `empty_mass_kg` | 5000 | kg | massa vazia, conferida contra `aircraft_empty` |
| `true_air_speed_m_s` | 77.1667 | m/s | TAS usada na estimativa de alcance |
| `wing_area_m2` | 20 | m² | área de referência aerodinâmica |
| `cl_zero` | 0.2 | adimensional | `CL` a ângulo de ataque zero |
| `cl_alpha_per_rad` | 5.5 | 1/rad | inclinação de `CL` por ângulo de ataque |
| `cl_max` | 1.4 | adimensional | limite absoluto de `CL` |
| `cd_zero` | 0.025 | adimensional | coeficiente de arrasto de perfil |
| `induced_drag_factor` | 0.045 | adimensional | fator `k` da polar de arrasto |
| `max_thrust_sea_level_N` | 60000 | N | empuxo máximo de referência ao nível do mar |
| `specific_fuel_consumption_kg_N_s` | 0.000018 | kg/(N·s) | consumo por empuxo e tempo |
| `throttle` | 0.15 | adimensional | comando de motor entre 0 e 1 |
| `angle_of_attack_rad` | 0.11 | rad | ângulo de ataque constante nesta versão |
| `initial_altitude_m` | 0 | m | altitude inicial |
| `initial_velocity_m_s` | 100 | m/s | velocidade inicial |
| `initial_flight_path_angle_rad` | 0 | rad | ângulo inicial da trajetória |
| `duration_s` | 120 | s | duração da simulação principal |
| `time_step_s` | 0.5 | s | passo máximo de integração |
| `gravity_m_s2` | 9.80665 | m/s² | aceleração gravitacional |

## Validação

O construtor e os setters rejeitam valores não finitos, massas/capacidades inválidas, acelerador fora de `[0,1]`, ângulos fora do limite e tabelas incompletas. Alterar capacidade, densidade ou fração inicial atualiza a massa de combustível; alterar massa vazia atualiza `aircraft_empty`. A massa inicial de `fuel` deve ser `fuel_capacity_m3 × fuel_density_kg_m3 × initial_fuel_fraction`. A atmosfera aceita altitudes de −500 m a 32000 m. Cada simulação aceita no máximo 100000 passos.

## Modelagem matemática

### 1. Combustível, massa e centro de gravidade

A massa inicial de combustível é determinada pelo volume, densidade e fração abastecida:

$$
m_{f,0}=V_{tank}\rho_f f_0.
$$

No exemplo, `3.785411784 × 800 × 0.9 = 2725.496 kg`. O consumo reduz a massa durante a simulação:

$$
\dot m_f=-\dot m_{comb}.
$$

O valor é limitado entre zero e a massa inicial. Sem combustível, o motor deixa de produzir empuxo. A massa e o peso total são:

$$
m(t)=m_{vazio}+m_{carga}+m_f(t)+\sum_j m_j,
\qquad W(t)=m(t)g.
$$

Como o combustível tem um braço próprio, o CG também varia:

$$
x_{CG}(t)=\frac{\sum_i m_i(t)x_i}{\sum_i m_i(t)}.
$$

O relatório mostra combustível queimado/restante e massa/CG iniciais e finais.

### 2. Atmosfera padrão

Usa-se uma atmosfera por camadas, limitada ao intervalo −500 m a 32 km. Na troposfera, até 11 km:

$$
T(h)=T_0+Lh,
\quad T_0=288.15\ \text{K},\quad L=-0.0065\ \text{K/m},
$$

$$
p(h)=p_0\left(\frac{T(h)}{T_0}\right)^{-g/(LR)},
\quad p_0=101325\ \text{Pa},\quad R=287.05287\ \text{J/(kg·K)}.
$$

De 11 km a 20 km a temperatura é constante e:

$$
p(h)=p_{11}\exp\left(-\frac{g(h-11000)}{RT_{11}}\right).
$$

De 20 km a 32 km, o gradiente volta a ser linear, com `+0.001 K/m`. Em todas as camadas:

$$
\rho=\frac{p}{RT},\qquad a=\sqrt{1.4RT},
$$

onde `ρ` é densidade e `a` é velocidade do som. O estado atmosférico é recalculado pela altitude atual.

### 3. Sustentação, estol e arrasto

O coeficiente de sustentação varia linearmente com ângulo de ataque $\alpha$:

$$C_L^{\text{raw}} = C_{L0} + C_{L\alpha}\alpha, \qquad C_L = \max\left(-C_{L\max},\ \min\left(C_L^{\text{raw}},\ C_{L\max}\right)\right)$$

Quando `|CLraw| > CLmax`, o relatório marca estol. O arrasto usa uma polar parabólica:

$$
C_D=C_{D0}+kC_L^2.
$$

Com pressão dinâmica `q=½ρV²`, as forças são:

$$
L=qSC_L,\qquad D=qSC_D.
$$

Assim, as forças mudam com densidade e velocidade. Os coeficientes não variam com Mach, Reynolds, configuração ou tempo.

### 4. Motor e consumo

O empuxo é aproximado por:

$$
T=T_{SL}\delta\left(\frac{\rho}{\rho_{SL}}\right)^{0.7}
\max\left(0.4,1-\frac{V}{1000}\right),
$$

onde `δ` é o acelerador. A vazão mássica de combustível é:

$$
\dot m_{comb}=c_TT,
$$

com `cT` em kg/(N·s). Este modelo genérico não é um mapa calibrado de motor real.

### 5. Movimento da aeronave

A aeronave é uma massa pontual 2D descrita por posição horizontal `x`, altitude `h`, velocidade `V`, ângulo de trajetória `γ` e massa de combustível `mf`:

$$
\dot x=V\cos\gamma,\qquad \dot h=V\sin\gamma,
$$

$$
\dot V=\frac{T-D}{m}-g\sin\gamma,
\qquad
\dot\gamma=\frac{L-mg\cos\gamma}{mV},
\qquad
\dot m_f=-\dot m_{comb}.
$$

O denominador `V` de `γ̇` é limitado inferiormente a `10⁻⁶ m/s`. A velocidade não fica negativa e o ângulo é limitado a `[-π/2, π/2]`. Forças, ambiente, motor, massa e CG são recalculados no estado corrente.

### 6. Integração RK4

Para `y'=f(y)`, Runge–Kutta de quarta ordem calcula:

$$
k_1=f(y_n),\quad k_2=f(y_n+\tfrac12\Delta t k_1),\quad
k_3=f(y_n+\tfrac12\Delta t k_2),\quad k_4=f(y_n+\Delta t k_3),
$$

$$
y_{n+1}=y_n+\frac{\Delta t}{6}(k_1+2k_2+2k_3+k_4).
$$

O último passo é encurtado para fechar exatamente a duração. Os testes comparam passos de 0.5 s e 0.25 s e limitam a diferença de distância final a 0.1 m no caso de referência.

### 7. Autonomia, alcance e reserva

A autonomia estimada usa o combustível inicial e a vazão calculada nas condições iniciais:

$$
E=\frac{m_{f,0}}{\dot m_{comb,0}}.
$$

O alcance usa TAS constante, `R=VTAS E`. Com reserva fracionária `r`:

$$
R_{reserva}=R(1-r).
$$

Essas estimativas não são a distância da trajetória temporal: elas supõem velocidade e consumo iguais aos valores iniciais.

### 8. Subida, tempo de subida e teto

A razão inicial de subida usa excesso de potência:

$$
ROC\approx\frac{V(T-D)}{W}.
$$

O tempo para atingir a altitude alvo é interpolado da trajetória RK4. O teto de serviço é obtido por busca binária na altitude em que `ROC` cai ao critério configurado, 0.5 m/s no exemplo. A busca usa o modelo de atmosfera e motor dependentes de altitude até 30 km. O teto é uma estimativa de desempenho e pode ser diferente da altitude alcançada na simulação curta.

### 9. Curva coordenada

Para velocidade `V`, gravidade `g` e inclinação de asa `φ`:

$$
n=\frac{1}{\cos\phi},\qquad
\omega=\frac{g\tan\phi}{V},\qquad
r=\frac{V^2}{g\tan\phi}.
$$

Também é calculado o `CL` necessário para sustentar o fator de carga; se superar `CLmax`, a curva é marcada como propensa a estol. As fórmulas assumem curva nivelada e velocidade constante.

### 10. Cenário de descida

A missão executa uma simulação separada com ângulo inicial negativo e acelerador zerado, recalculando aerodinâmica, ambiente e velocidade com RK4. O exemplo usa −3° e 30 s. A trajetória pode alterar o ângulo por efeito das forças; não é uma descida comandada com razão vertical constante.

## Saída e testes

O relatório inclui parâmetros, estado atmosférico inicial, coeficientes/forças, empuxo/consumo, autonomia, alcance com reserva, série temporal resumida, combustível/massa/CG inicial e final, subida, teto, curva e descida. `main.R` atualiza `aircraft_performance_analysis.txt` ao executar.

## Limitações

- Modelo 2D de massa pontual: não há atitude, controle, vento, terreno, forças laterais ou dinâmica rotacional.
- O ângulo de ataque é fixo; não existe controlador de velocidade ou altitude.
- Motor e consumo são aproximações genéricas, sem calibração para uma aeronave real.
- A reserva reduz a estimativa de alcance, mas não bloqueia o consumo de combustível na integração.
- O alcance nominal assume TAS e condição do motor constantes; não integra uma rota de longa distância.
- Teto e curva são análises aproximadas, não simulações completas dessas manobras.
