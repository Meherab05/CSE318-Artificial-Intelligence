#include<iostream>
#include <vector>
#include <cmath>
#include <cstdlib>
#include <utility>
#include <queue>
#include <set>

using namespace std;

int Inversion_count(vector<int> current_board){
    int cnt=0,n=current_board.size();
    for(int i=0;i<n-1;i++){
        for(int j=i+1;j<n;j++){
            if(current_board[i]==0 || current_board[j]==0){
                continue;
            }
            if(current_board[i]>current_board[j]){
                cnt++;
            }
        }
    }
    return cnt;
}


bool solvable(vector<int> board, int k){
    int inversion_count=Inversion_count(board);
    if(k%2 && ! (inversion_count % 2)){
        return true;
    }
    
    int blank_row=0;
    for(int i=0;i<k*k;i++){
        if(board[i]==0){
            blank_row=k-i/k;
            break;
        }
    }
    
    
    if(!(k%2) && !(blank_row%2) && inversion_count%2){
        return true;
    }
    if(!(k%2) && (blank_row%2) && !(inversion_count%2)){
        return true;
    }
    return false;
}

int hammining_distance(vector<int> current_board){
    int n=current_board.size(),cnt=0;
    for(int i=0;i<n;i++){
        if(current_board[i] == 0) continue;
        if(current_board[i]!=(i+1)) cnt++;
    }
    return cnt;
}

int manhattan_distance(vector<int>current_board){
    int n=current_board.size(),cnt=0;
    int k=sqrt(n);
    for(int i=0;i<n;i++){
        if(current_board[i] == 0) continue;
        int row=i/k+1,col=i%k+1;
        int correct_row=(current_board[i]-1)/k+1,correct_col=(current_board[i]-1)%k+1;
        cnt+=(abs(row-correct_row)+abs(col-correct_col));
    }
    return cnt;
}

double euclidean_distance(vector<int>current_board){
    int n=current_board.size();
    double cnt=0;
    int k=round(sqrt(n));
    for(int i=0;i<n;i++){
        if(current_board[i] == 0) continue;
        double row=i/k+1,col=i%k+1;
        double correct_row=(current_board[i]-1)/k+1,correct_col=(current_board[i]-1)%k+1;
        cnt+=(sqrt(pow(row-correct_row,2)+pow(col-correct_col,2)));
    }
    return cnt;
}
int linear_conflict(vector<int>current_board){
    int n=current_board.size();
    int k=round(sqrt(n)),row_conflict=0,col_conflict=0;
    for(int i=0;i<k;i++){
        vector<int> row_vector;
        vector<int> col_vector;
        for(int j=0;j<k;j++){
            int row_val = current_board[i*k+j];
            if(row_val != 0 && (row_val-1)/k == i){
                row_vector.push_back(row_val);
            }
            int col_val = current_board[j*k+i];
            if(col_val != 0 && (col_val-1)%k == i){
                col_vector.push_back(col_val);
            }
        }
        row_conflict += Inversion_count(row_vector);
        col_conflict += Inversion_count(col_vector);
    }
    return 2*(row_conflict+col_conflict)+manhattan_distance(current_board);
}
int custom_heuristic(vector<int> current_board){
    int k=sqrt(current_board.size());
    int row_mismatched=k;
    for(int i=0;i<k;i++){
        for(int j=0;j<k;j++){
            int goal_val = (i == k - 1 && j == k - 1) ? 0 : (i * k + j + 1);
            if(goal_val!=current_board[i*k+j]){break;}
            else if(j==k-1){
                row_mismatched--;
            }
        }
    }
    return row_mismatched;
}
struct Search_Node {
    vector<int> current_board;
    int moves;
    double priority_value;
    Search_Node* previous;
};

struct CompareNode {
    bool operator()(const Search_Node* a, const Search_Node* b) const {
        return a->priority_value > b->priority_value;
    }
};

double get_heuristic_val(vector<int> board, int heuristic){
    if(heuristic == 1) return hammining_distance(board);
    if(heuristic == 2) return manhattan_distance(board);
    if(heuristic == 3) return euclidean_distance(board);
    if(heuristic == 4) return linear_conflict(board);
    if(heuristic == 5) return custom_heuristic(board);
    return 0;
}

void solve(vector<int> current_board, int heuristic=4, double weight=1.0){
    int k=sqrt(current_board.size());
    int explored=0;
    priority_queue<Search_Node*, vector<Search_Node*>, CompareNode> pq;
    double h=get_heuristic_val(current_board, heuristic);
    pq.push(new Search_Node{current_board, 0, weight*h, nullptr});

    set<vector<int>> visited;

    Search_Node* current=pq.top();
    pq.pop();

    while(get_heuristic_val(current->current_board, heuristic)!=0){
        if(visited.count(current->current_board)==0){
            visited.insert(current->current_board);
            explored++;

            current_board=current->current_board;
            for(int i=0;i<k;i++){
                for(int j=0;j<k;j++){
                    if(current_board[i*k+j]==0){
                      if(i-1>=0){
                        vector<int>temp=current_board;
                        swap(temp[i*k+j],temp[(i-1)*k+j]);
                        if(visited.count(temp)==0){
                            pq.push(new Search_Node{temp,current->moves+1,current->moves+1+weight*get_heuristic_val(temp,heuristic),current});
                        }
                      }
                      if(i+1<k){
                        vector<int>temp=current_board;
                        swap(temp[i*k+j],temp[(i+1)*k+j]);
                        if(visited.count(temp)==0){
                            pq.push(new Search_Node{temp,current->moves+1,current->moves+1+weight*get_heuristic_val(temp,heuristic),current});
                        }
                      }
                      if(j-1>=0){
                        vector<int>temp=current_board;
                        swap(temp[i*k+j],temp[i*k+j-1]);
                        if(visited.count(temp)==0){
                            pq.push(new Search_Node{temp,current->moves+1,current->moves+1+weight*get_heuristic_val(temp,heuristic),current});
                        }
                      }
                      if(j+1<k){
                        vector<int>temp=current_board;
                        swap(temp[i*k+j],temp[i*k+j+1]);
                        if(visited.count(temp)==0){
                            pq.push(new Search_Node{temp,current->moves+1,current->moves+1+weight*get_heuristic_val(temp,heuristic),current});
                        }
                      }
                    }
                }
            }
        }

        if(pq.empty()) break;
        current=pq.top();
        pq.pop();
    }
    explored++;

    vector<vector<int>> solution_path;
    Search_Node* temp=current;
    while(temp!=nullptr){
        solution_path.push_back(temp->current_board);
        temp=temp->previous;
    }

    cout<<"Minimum number of moves = "<<solution_path.size()-1<<endl;
    cerr<<"Explored = "<<explored<<endl;
    for(int i=solution_path.size()-1;i>=0;i--){
        auto &x=solution_path[i];
        for(int r=0;r<k;r++){
            for(int c=0;c<k;c++){
                if(c>0) cout<<" ";
                cout<<x[r*k+c];
            }
            cout<<endl;
        }
        cout<<endl;
    }
}

int main(int argc, char* argv[]){
    int heuristic = 4;
    double weight = 1.0;
    if(argc > 1){
        heuristic = atoi(argv[1]);
    }
    if(argc > 2){
        weight = atof(argv[2]);
    }
    freopen("input.txt","r",stdin);
    freopen("output.txt","w",stdout);
    int k;
    if(!(cin>>k)) return 0;
    vector<int> current_board(k*k);
    for(int i=0;i<k*k;i++){
        cin>>current_board[i];
    }
    if(!solvable(current_board,k)){
        cout<<"Unsolvable puzzle"<<endl;
        return 0;
    }
    solve(current_board,heuristic,weight);
    return 0;
}